(* What Message, Writer and Session share. Only they can see it. *)

open Pure
module Grow = Colstore.Grow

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
external allocate : int -> bytes @@ stateless = "caml_create_bytes"
external freeze : bytes -> string @@ stateless = "%bytes_to_string"
external unsafe_blit : bytes -> int -> bytes -> int -> int -> unit @@ stateless
  = "caml_blit_bytes" [@@noalloc]

let copy b i n log =
  let dst = allocate n in
  for j = 0 to n - 1 do
    let c = get b (i+j) in put dst j (if log && c = '\001' then '|' else c)
  done;
  freeze dst

(* Where the field is in [fields], from [i] on, or -1. *)
let rec find (m : message @ local) k i =
  if i >= m.stop then -1 else if m.fields.(i) = k then i else find m k (i+3)

(* Whether the bytes at [i] are the first [n] of [s]. *)
let rec matches b i s n =
  n = 0 || (get b (i+n-1) = at s (n-1) && matches b i s (n-1))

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

(* {1 Dates} Days are since 1970. *)

let month_days y = function
  | 2 -> if y mod 4 = 0 && (y mod 100 <> 0 || y mod 400 = 0) then 29 else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

let january year =
  let y = year - 1 in
  365 * y + y / 4 - y / 100 + y / 400 - 719162

(* {1 Writing} *)

(* The blit is inside both: [pos] <= [size w.bytes] <= [size bytes]. *)
let[@zero_alloc assume] [@inline never] grow (w : writer @ local) need =
  let bytes = allocate (Grow.next ~have:(size w.bytes) ~need) in
  unsafe_blit w.bytes 0 bytes 0 w.pos;
  w.bytes <- bytes

let reserve (w : writer @ local) n = if w.pos + n > size w.bytes then grow w (w.pos+n)
let add (w : writer @ local) c = reserve w 1; put w.bytes w.pos c; w.pos <- w.pos + 1
let separator (w @ local) = add w '\001'
let text (w @ local) s =
  reserve w (length s);
  for i = 0 to length s - 1 do put w.bytes (w.pos+i) (at s i) done;
  w.pos <- w.pos + length s

(* At least [width] digits, without the sign. [n] stays negative on the way
   down, because [-min_int] doesn't fit. *)
let rec digits (w @ local) n width =
  if width > 1 || n <= -10 || n >= 10 then digits w (n/10) (width-1);
  add w (at "0123456789" (abs (n mod 10)))

let number (w @ local) n = if n < 0 then add w '-'; digits w n 1
let tag (w @ local) n = digits w n 1; add w '='
let integer (w @ local) k n = tag w k; number w n; separator w
let field (w @ local) k s = tag w k; text w s; separator w

let floor n d = n / d - (if n mod d < 0 then 1 else 0)

let timestamp (w @ local) k ns =
  let ms = floor ns 1_000_000 in
  let day = floor ms 86_400_000 in
  let t = ms - day * 86_400_000 in
  (* Within a year of the right one. *)
  let y = 1970 + floor (4 * day) 1461 in
  let y = if january y > day then y-1 else if january (y+1) <= day then y+1 else y in
  let m = ref 1 and d = ref (day - january y + 1) in
  while !d > month_days y !m do d := !d - month_days y !m; incr m done;
  tag w k; digits w y 4; digits w !m 2; digits w !d 2;
  add w '-'; digits w (t/3600000) 2; add w ':'; digits w (t/60000 mod 60) 2;
  add w ':'; digits w (t/1000 mod 60) 2; add w '.'; digits w (t mod 1000) 3; separator w

(* {1 Reading} *)

let checksum b start stop =
  let sum = ref 0 in
  for i = start to stop-1 do sum := !sum + code (get b i) done;
  !sum land 255

(* The number these digits make, or -1 if they aren't all digits, there are none
   or it doesn't fit. *)
let unsigned b start stop =
  let n = ref 0 in
  for i = start to stop-1 do
    let d = code (get b i) - 48 in
    n := if d < 0 || d > 9 || !n < 0 || !n > (max_int-d)/10 then -1 else 10 * !n + d
  done;
  if stop = start then -1 else !n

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
   before [pos] have been read. When the next one hasn't all arrived, [equals] and
   [scanned] are how far we looked for its [=] and its end, so as not to look
   there again. *)
type cursor = {
  m : message; mutable start : int; mutable pos : int;
  mutable equals : int; mutable scanned : int;
}

let cursor buf =
  { m = { buf; fields = Grow.ints 96; first = 0; stop = 0; kind = ""; seq = 0;
          sent = 0; again = false };
    start = 0; pos = 0; equals = 0; scanned = 0 }

let restart c off =
  c.start <- off; c.pos <- off; c.equals <- off; c.scanned <- off; c.m.stop <- 0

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
  let eq = ref (Int.max p c.equals) in
  while !eq < limit && get b !eq <> '=' && get b !eq <> '\001' do incr eq done;
  c.equals <- !eq;
  if !eq = limit then false else
  let k = if get b !eq = '=' then Int.max 0 (unsigned b p !eq) else 0 in
  let start = if k = 0 then p else !eq+1 in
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
  | Damaged  (* Skipped. The cursor is where to look for the next. *)
  | Complete

let skip c off = restart c off; Damaged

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
let overlong b p limit =
  p+7 <= limit && matches b p "10=" 3 &&
  get b (p+3) <> '\001' && get b (p+4) <> '\001' && get b (p+5) <> '\001' &&
  get b (p+6) <> '\001'

(* Read on until the message at [start] is whole. The lengths of data fields
   apart, this goes by separators, not by what the message says of its length:
   when that is wrong it must not swallow the message after. *)
let[@zero_alloc] rec frame c limit =
  let p = c.pos and b = c.m.buf in
  if p > c.start && p+5 <= limit && matches b p "8=FIX" 5 then skip c p
  else if overlong b p limit then skip c (if get b (p+6) = '8' then p+6 else p+7)
  else if not (read_field c limit) then
    if limit - c.start >= longest then skip c limit else More
  else if c.m.fields.(c.m.stop-3) = 10 then
    if sound c p then Complete else skip c c.pos
  else if c.pos - c.start >= longest then skip c c.pos
  else frame c limit
