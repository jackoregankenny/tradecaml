(* What Message, Writer and Session share. Only they can see it. *)

open Pure
module Grow = Colstore.Grow
module Civil = Cal.Civil

(* A message being written: the first [pos] bytes. *)
type writer = { mutable bytes : bytes; mutable pos : int }

(* A message in [buf]. Each field is three entries of [fields]: its tag, then
   where its value starts and stops. The message is the entries from [first] up to
   [stop]: all of them, or one entry of a group. A tag that isn't a number is 0,
   and that of data which isn't as long as it should be is negative. *)
type message = {
  mutable buf : bytes; mutable fields : int array; mutable first : int; mutable stop : int;
  mutable kind : string; mutable seq : int; mutable sent : int; mutable again : bool;
}

(* As in Pure, the compiler takes our word that these are stateless. None keeps
   its arguments. [allocate] doesn't clear the bytes: read none before writing it.
   [unsafe_blit] doesn't check that both ranges are inside. *)
external get : bytes -> int -> char @@ stateless = "%bytes_safe_get"
external put : bytes -> int -> char -> unit @@ stateless = "%bytes_safe_set"
external size : bytes -> int @@ stateless = "%bytes_length"
external length : string -> int @@ stateless = "%string_length"
external at : string -> int -> char @@ stateless = "%string_safe_get"
external code : char -> int @@ stateless = "%identity"
external of_code : int -> char @@ stateless = "%identity"
external allocate : int -> bytes @@ stateless = "caml_create_bytes"
external freeze : bytes -> string @@ stateless = "%bytes_to_string"
external four : bytes -> int -> int32 @@ stateless = "%caml_bytes_get32"
external of_int32 : int32 -> int @@ stateless = "%int32_to_int"
external unsafe_blit : bytes -> int -> bytes -> int -> int -> unit @@ stateless
  = "caml_blit_bytes" [@@noalloc]

let copy b i n log =
  let dst = allocate n in
  for j = 0 to n - 1 do
    let c = get b (i+j) in put dst j (if log && c = '\001' then '|' else c)
  done;
  freeze dst

(* Where the field is in [fields], from [i] on, or -1. *)
let find (m : message @ local) k i =
  let fields = m.fields and stop = m.stop and i = ref i in
  while !i < stop && fields.(!i) <> k do i := !i + 3 done;
  if !i < stop then !i else -1

(* Whether the bytes at [i] are the first [n] of [s]. *)
let matches b i s n =
  let j = ref 0 in
  while !j < n && get b (i + !j) = at s !j do incr j done;
  !j = n

(* Whether [s] is at [i], and before [limit]. Few fields get past its first
   character. *)
let[@inline] starts b i limit s =
  i + length s <= limit && get b i = at s 0 && matches b i s (length s)

let check_text s =
  if length s = 0 then invalid_arg "Fix: empty value";
  for i = 0 to length s - 1 do
    if at s i = '\001' then invalid_arg "Fix: separator in a value"
  done

let check_tag = function
  | 8 | 9 | 10 | 34 | 35 | 43 | 49 | 52 | 56 | 122 ->
      invalid_arg "Fix: the session writes this tag"
  | n -> if n < 1 then invalid_arg "Fix: a tag must be positive"

let check_places n = if n < 0 || n > 18 then invalid_arg "Fix: places must be from 0 to 18"

(* {1 Writing} *)

(* The blit is inside both: [pos] <= [size w.bytes], as checked, <= [size bytes]. *)
let[@zero_alloc assume] [@inline never] grow (w : writer @ local) need =
  if w.pos > size w.bytes then invalid_arg "Fix: outside the buffer";
  let bytes = allocate (Grow.next ~have:(size w.bytes) ~need) in
  unsafe_blit w.bytes 0 bytes 0 w.pos;
  w.bytes <- bytes

let[@inline] reserve (w : writer @ local) n = if w.pos + n > size w.bytes then grow w (w.pos+n)
let[@inline] add (w : writer @ local) c = reserve w 1; put w.bytes w.pos c; w.pos <- w.pos + 1
let separator (w @ local) = add w '\001'
let text (w @ local) s =
  reserve w (length s);
  for i = 0 to length s - 1 do put w.bytes (w.pos+i) (at s i) done;
  w.pos <- w.pos + length s

(* At least [width] digits, without the sign. A negative [n] stays so until each
   digit is alone, because [-min_int] doesn't fit. *)
let digits (w : writer @ local) n width =
  let count = ref 1 and rest = ref (n/10) in
  while !rest <> 0 do incr count; rest := !rest/10 done;
  let count = Int.max !count width in
  reserve w count;
  rest := n;
  for i = w.pos + count - 1 downto w.pos do
    put w.bytes i (of_code (48 + abs (!rest mod 10)));
    rest := !rest/10
  done;
  w.pos <- w.pos + count

let number (w @ local) n = if n < 0 then add w '-'; digits w n 1
let tag (w @ local) n = digits w n 1; add w '='
let integer (w @ local) k n = tag w k; number w n; separator w
let field (w @ local) k s = tag w k; text w s; separator w

let floor n d = n / d - (if n mod d < 0 then 1 else 0)

let timestamp (w @ local) k ns =
  let ms = floor ns 1_000_000 in
  let day = floor ms 86_400_000 in
  let t = ms - day * 86_400_000 in
  let #(year, month, date) = Civil.civil day in
  tag w k; digits w year 4; digits w month 2; digits w date 2;
  add w '-'; digits w (t/3600000) 2; add w ':'; digits w (t/60000 mod 60) 2;
  add w ':'; digits w (t/1000 mod 60) 2; add w '.'; digits w (t mod 1000) 3; separator w

(* {1 Reading} *)

(* The sum of the bytes, modulo 256. Takes four at a time, in two lanes of 16 bits
   so that they can't carry into each other. *)
let checksum b start stop =
  let lanes = 0x00FF00FF in
  let sum = ref 0 and i = ref start in
  while !i + 4 <= stop do
    let x = of_int32 (four b !i) in
    sum := (!sum + (x land lanes) + ((x lsr 8) land lanes)) land lanes;
    i := !i + 4
  done;
  sum := !sum + !sum lsr 16;
  while !i < stop do sum := !sum + code (get b !i); incr i done;
  !sum land 255

(* The number these digits make, or -1 if they aren't all digits, there are none
   or it doesn't fit. *)
let unsigned b start stop =
  let n = ref 0 in
  for i = start to stop-1 do
    let d = code (get b i) - 48 in
    (* Past max_int it turns negative, and stays so. *)
    n := if d < 0 || d > 9 || !n < 0 || !n > max_int/10 then -1 else 10 * !n + d
  done;
  if stop = start || !n < 0 then -1 else !n

(* The data field that follows this length, or 0. Every pair of FIX 5.0 SP2,
   which has those of the versions before it. *)
let data_after = function
  | 93 -> 89 | 1525 -> 1527 | 1678 -> 1697
  | 43109 -> 42684 | 43110 -> 42486 | 43111 -> 42982
  | 2372 | 2494 | 2522 | 2802 | 2809 | 2815 as k -> k-1
  | 90 | 95 | 212 | 348 | 350 | 352 | 354 | 356 | 358 | 360 | 362 | 364 | 445 | 618 | 621
  | 1184 | 1277 | 1280 | 1282 | 1397 | 1401 | 1403 | 1468 | 1578 | 1620 | 1664 | 1733
  | 1871 | 1874 | 2072 | 2074 | 2111 | 2179 | 2287 | 2351 | 2481 | 2637 | 2651 | 2665
  | 2715 | 2718 | 2721 | 2797 | 40004 | 40008 | 40978 | 40980 | 40982 | 40984 | 40986
  | 40988 | 41083 | 41101 | 41107 | 41256 | 41320 | 41324 | 41458 | 41476 | 41482
  | 41653 | 41710 | 41806 | 41811 | 41873 | 41969 | 42025 | 42171 | 42451 | 42652
  | 42947 as k -> k+1
  | _ -> 0

let longest = 1_000_000

(* The place of one message in a buffer. It starts at [start], and the fields
   before [pos] have been read. When the next one hasn't all arrived, [scanned] is
   how far we looked for its end, so as not to look there again. *)
type cursor = { m : message; mutable start : int; mutable pos : int; mutable scanned : int }

let cursor buf =
  { m = { buf; fields = Grow.ints 96; first = 0; stop = 0; kind = ""; seq = 0;
          sent = 0; again = false };
    start = 0; pos = 0; scanned = 0 }

let restart c off =
  c.start <- off; c.pos <- off; c.scanned <- off; c.m.stop <- 0

(* Whether the next field, if its tag is [k], is data whose length we have just
   read. *)
let is_data m k =
  let i = m.stop in
  i >= 9 && data_after m.fields.(i-3) = k && m.fields.(3) = 9

(* Where that data stops if it starts at [start], or -1 if that is past the end of
   the message. Then one of the lengths is wrong, and where it says the data stops
   might never come. *)
let data_stop m start =
  let i = m.stop in
  let data = unsigned m.buf m.fields.(i-2) m.fields.(i-1) in
  let body = unsigned m.buf m.fields.(4) m.fields.(5) in
  if data < 0 || data > longest || body > longest || start + data > m.fields.(5) + body then -1
  else start + data

(* Read the next field, if it is all there. *)
let[@zero_alloc] read_field c limit =
  let m = c.m and p = c.pos in
  let b = m.buf and i = m.stop in
  let tag = ref 0 and at = ref p in
  while !at < limit && get b !at >= '0' && get b !at <= '9' && !tag < max_int/10 do
    tag := 10 * !tag + code (get b !at) - 48; incr at
  done;
  if !at = limit then false else
  let k = if get b !at = '=' then !tag else 0 in
  let start = if k = 0 then p else !at+1 in
  let data = k > 0 && is_data m k in
  let stop = ref (if data then data_stop m start else -1) in
  let measured = !stop >= 0 in
  if not measured then begin
    stop := Int.max start c.scanned;
    while !stop < limit && get b !stop <> '\001' do incr stop done;
    c.scanned <- !stop
  end;
  if !stop >= limit then false else begin
    if i+3 > Array.length m.fields then m.fields <- Grow.ints_keep m.fields (2*i) ~fill:0;
    m.fields.(i) <- (if data && not (measured && get b !stop = '\001') then -k else k);
    m.fields.(i+1) <- start; m.fields.(i+2) <- !stop;
    m.stop <- i+3; c.pos <- !stop+1;
    true
  end

type frame =
  | More  (* The rest hasn't arrived. *)
  | Complete
  | Damaged  (* Skipped. The cursor is where to look for the next. *)
  | Lost  (* Damaged, and what looks like the next might be data inside it. *)

(* Whether any field read is data or its length. The two tags are next to each
   other but for a few. *)
let has_data m =
  let found = ref false and i = ref 0 in
  while !i < m.stop do
    (match abs m.fields.(!i) with
     | 0 -> ()
     | 89 | 1527 | 1697 | 42486 | 42684 | 42982 -> found := true
     | k ->
         if data_after k > 0 || data_after (k-1) = k || data_after (k+1) = k then found := true);
    i := !i + 3
  done;
  !found

let skip c off =
  let lost = has_data c.m in
  restart c off;
  if lost then Lost else Damaged

(* Whether the fields up to the checksum, which starts at [p], add up. *)
let sound c p =
  let m = c.m in
  let b = m.buf and f = m.fields and i = m.stop-3 in
  i >= 9 && f.(0) = 8 && f.(3) = 9 && f.(6) = 35 &&
  (* No zeros before those tags, and three digits after this one. *)
  f.(1) = c.start+2 && f.(4) = f.(2)+3 && f.(7) = f.(5)+4 && f.(i+1) = p+3 && c.pos = p+7 &&
  c.pos - c.start <= longest &&
  unsigned b f.(4) f.(5) = p - f.(5) - 1 &&
  unsigned b (p+3) (p+6) = checksum b c.start p

(* Whether a checksum of more than three digits, or without its separator, starts
   at [p]. What follows may be the next message. *)
let[@inline] overlong b p limit =
  starts b p (limit-4) "10=" &&
  get b (p+3) <> '\001' && get b (p+4) <> '\001' && get b (p+5) <> '\001' &&
  get b (p+6) <> '\001'

(* Read on until the message at [start] is whole. Data fields apart, this goes by
   separators, not by what the message says of its length: when that is wrong it
   must not swallow the message after. *)
let[@zero_alloc] rec frame c limit =
  let p = c.pos and b = c.m.buf in
  if p > c.start && starts b p limit "8=FIX" then skip c p
  else if overlong b p limit then skip c (if get b (p+6) = '8' then p+6 else p+7)
  else if not (read_field c limit) then
    (* What starts at [p] may be the next message. *)
    if limit - c.start >= longest then skip c (if p > c.start then p else limit) else More
  else if c.m.fields.(c.m.stop-3) = 10 then
    if sound c p then Complete else skip c c.pos
  else if c.pos - c.start >= longest then skip c c.pos
  else frame c limit
