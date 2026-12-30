(* What Message, Writer and Session share. Only they can see it.

   Invariants:
   - [m.fields] holds [m.stop / 3] field triples [(tag, start, stop)] in
     [0 .. m.stop - 1], with [0 <= start <= stop <= size m.buf] and
     [m.stop <= Array.length m.fields].
   - [m.tag_index] has length 256. For each tag [k] in [1 .. 255],
     [m.tag_index.(k)] is the index in [m.fields] of the first occurrence of [k]
     in [0 .. m.stop - 1], or -1 if absent.
   - [m.bad] is true whenever any field in [0 .. m.stop - 1] has tag <= 0 or an
     empty value ([start = stop]).
   - For a cursor [c] passed to [frame] or [read_field] with [limit],
     [0 <= c.start <= c.pos <= limit <= size c.m.buf].
   - [c.expect_data] is [data_after prev] when [m.stop >= 9 && m.fields.(3) = 9]
     and [prev = m.fields.(m.stop - 3)], or 0 otherwise. *)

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
  tag_index : int array; mutable bad : bool;
}

(* As in Pure, the compiler takes our word that these are stateless. None keeps
   its arguments. [allocate] doesn't clear the bytes: read none before writing it.
   [unsafe_blit] and [unsafe_blit_string] don't check that ranges are inside. *)
external get : bytes -> int -> char @@ stateless = "%bytes_safe_get"
external unsafe_get : bytes -> int -> char @@ stateless = "%bytes_unsafe_get"
external put : bytes -> int -> char -> unit @@ stateless = "%bytes_safe_set"
external unsafe_put : bytes -> int -> char -> unit @@ stateless = "%bytes_unsafe_set"
external size : bytes -> int @@ stateless = "%bytes_length"
external length : string -> int @@ stateless = "%string_length"
external at : string -> int -> char @@ stateless = "%string_safe_get"
external unsafe_at : string -> int -> char @@ stateless = "%string_unsafe_get"
external code : char -> int @@ stateless = "%identity"
external of_code : int -> char @@ stateless = "%identity"
external allocate : int -> bytes @@ stateless = "caml_create_bytes"
external freeze : bytes -> string @@ stateless = "%bytes_to_string"
external four : bytes -> int -> int32 @@ stateless = "%caml_bytes_get32u"
external of_int32 : int32 -> int @@ stateless = "%int32_to_int"
external unsafe_blit : bytes -> int -> bytes -> int -> int -> unit @@ stateless
  = "caml_blit_bytes" [@@noalloc]
external unsafe_blit_string : string -> int -> bytes -> int -> int -> unit @@ stateless
  = "caml_blit_string" [@@noalloc]

let two_digits =
  "0001020304050607080910111213141516171819202122232425262728293031323334353637383940414243444546474849\
   5051525354555657585960616263646566676869707172737475767778798081828384858687888990919293949596979899"

(* Caller guarantees [0 <= pos && pos + 2 <= size b] and [0 <= n <= 99]. *)
let[@inline] put2 b pos n =
  let i = n lsl 1 in
  unsafe_put b pos (unsafe_at two_digits i);
  unsafe_put b (pos + 1) (unsafe_at two_digits (i + 1))

let copy b i n log =
  let dst = allocate n in
  if not log then begin
    if i < 0 || n < 0 || i + n > size b then invalid_arg "Fix: copy out of range";
    unsafe_blit b i dst 0 n
  end else
    for j = 0 to n - 1 do
      let c = get b (i+j) in unsafe_put dst j (if c = '\001' then '|' else c)
    done;
  freeze dst

let find_linear (m : message @ local) k i =
  let fields = m.fields and stop = m.stop and i = ref i in
  while !i < stop && Array.unsafe_get fields !i <> k do i := !i + 3 done;
  if !i < stop then !i else -1

(* Where the field is in [fields], from [i] on, or -1.
   Group entries always start at [first >= 3], so [i = 0] is a full message
   and [m.tag_index] gives the first occurrence in O(1). *)
let[@inline] find (m : message @ local) k i =
  if i = 0 && k > 0 && k < 256 then Array.unsafe_get m.tag_index k
  else find_linear m k i

(* Whether the bytes at [i] are the first [n] of [s].
   Callers pass [0 <= i && i + n <= size b] and [0 <= n <= length s]. *)
let[@inline] matches b i s n =
  if i < 0 || n < 0 || i + n > size b || n > length s then false
  else
    let j = ref 0 in
    while !j < n && unsafe_get b (i + !j) = unsafe_at s !j do incr j done;
    !j = n

(* Whether [s] is at [i], and before [limit]. Few fields get past its first
   character. *)
let[@inline] starts b i limit s =
  let n = length s in
  i + n <= limit && unsafe_get b i = unsafe_at s 0 && matches b i s n

let[@inline] check_text s =
  let n = length s in
  if n = 0 then invalid_arg "Fix: empty value";
  for i = 0 to n - 1 do
    if unsafe_at s i = '\001' then invalid_arg "Fix: separator in a value"
  done

let[@inline] check_tag = function
  | 8 | 9 | 10 | 34 | 35 | 43 | 49 | 52 | 56 | 122 ->
      invalid_arg "Fix: the session writes this tag"
  | n -> if n < 1 then invalid_arg "Fix: a tag must be positive"

let[@inline] check_places n = if n < 0 || n > 18 then invalid_arg "Fix: places must be from 0 to 18"

let[@inline] pow10 = function
  | 0 -> 1 | 1 -> 10 | 2 -> 100 | 3 -> 1_000 | 4 -> 10_000 | 5 -> 100_000
  | 6 -> 1_000_000 | 7 -> 10_000_000 | 8 -> 100_000_000 | 9 -> 1_000_000_000
  | 10 -> 10_000_000_000 | 11 -> 100_000_000_000 | 12 -> 1_000_000_000_000
  | 13 -> 10_000_000_000_000 | 14 -> 100_000_000_000_000 | 15 -> 1_000_000_000_000_000
  | 16 -> 10_000_000_000_000_000 | 17 -> 100_000_000_000_000_000
  | _ -> 1_000_000_000_000_000_000

(* {1 Writing} *)

(* The blit is inside both: [pos] <= [size w.bytes], as checked, <= [size bytes]. *)
let[@zero_alloc assume] [@inline never] grow (w : writer @ local) need =
  if w.pos > size w.bytes then invalid_arg "Fix: outside the buffer";
  let bytes = allocate (Grow.next ~have:(size w.bytes) ~need) in
  unsafe_blit w.bytes 0 bytes 0 w.pos;
  w.bytes <- bytes

let[@inline] reserve (w : writer @ local) n = if w.pos + n > size w.bytes then grow w (w.pos+n)

(* After [reserve w n], [w.pos + n <= size w.bytes]. *)
let[@inline] add (w : writer @ local) c =
  reserve w 1; unsafe_put w.bytes w.pos c; w.pos <- w.pos + 1

let[@inline] separator (w @ local) = add w '\001'

let[@inline] text (w @ local) s =
  let n = length s in
  reserve w n;
  unsafe_blit_string s 0 w.bytes w.pos n;
  w.pos <- w.pos + n

let uint_len n =
  if n < 10 then 1
  else if n < 100 then 2
  else if n < 1000 then 3
  else if n < 10_000 then 4
  else
    let count = ref 5 and rest = ref (n / 100_000) in
    while !rest <> 0 do incr count; rest := !rest / 10 done;
    !count

let digits_slow (w : writer @ local) n width =
  let count = ref 1 and rest = ref (n/10) in
  while !rest <> 0 do incr count; rest := !rest/10 done;
  let count = Int.max !count width in
  reserve w count;
  let b = w.bytes and start = w.pos in
  rest := n;
  for i = start + count - 1 downto start do
    unsafe_put b i (of_code (48 + abs (!rest mod 10)));
    rest := !rest/10
  done;
  w.pos <- start + count

(* At least [width] digits, without the sign. A negative [n] stays so until each
   digit is alone, because [-min_int] doesn't fit. *)
let[@inline] digits (w : writer @ local) n width =
  if n >= 0 then begin
    if n < 100 && width <= 2 then begin
      if n < 10 && width <= 1 then begin
        reserve w 1;
        unsafe_put w.bytes w.pos (of_code (48 + n));
        w.pos <- w.pos + 1
      end else begin
        reserve w 2;
        put2 w.bytes w.pos n;
        w.pos <- w.pos + 2
      end
    end else if n < 1000 && width <= 3 then begin
      reserve w 3;
      let b = w.bytes and p = w.pos and q = n / 100 in
      unsafe_put b p (of_code (48 + q));
      put2 b (p + 1) (n - q * 100);
      w.pos <- p + 3
    end else begin
      let count = Int.max (uint_len n) width in
      reserve w count;
      let b = w.bytes and start = w.pos in
      let i = ref (start + count) and rest = ref n in
      while !rest >= 100 do
        let q = !rest / 100 in
        i := !i - 2;
        put2 b !i (!rest - q * 100);
        rest := q
      done;
      if !rest >= 10 then begin
        i := !i - 2;
        put2 b !i !rest
      end else begin
        decr i;
        unsafe_put b !i (of_code (48 + !rest))
      end;
      while !i > start do decr i; unsafe_put b !i '0' done;
      w.pos <- start + count
    end
  end else digits_slow w n width

let[@inline] number (w @ local) n = if n < 0 then add w '-'; digits w n 1

let[@inline] tag (w @ local) k =
  if k >= 0 && k < 100 then begin
    if k < 10 then begin
      reserve w 2;
      let b = w.bytes and p = w.pos in
      unsafe_put b p (of_code (48 + k));
      unsafe_put b (p + 1) '=';
      w.pos <- p + 2
    end else begin
      reserve w 3;
      let b = w.bytes and p = w.pos in
      put2 b p k;
      unsafe_put b (p + 2) '=';
      w.pos <- p + 3
    end
  end else if k >= 100 && k < 1000 then begin
    reserve w 4;
    let b = w.bytes and p = w.pos and q = k / 100 in
    unsafe_put b p (of_code (48 + q));
    put2 b (p + 1) (k - q * 100);
    unsafe_put b (p + 3) '=';
    w.pos <- p + 4
  end else (digits w k 1; add w '=')

let[@inline] integer (w @ local) k n = tag w k; number w n; separator w
let[@inline] field (w @ local) k s = tag w k; text w s; separator w

let[@inline] floor n d =
  if n >= 0 then n / d else n / d - (if n mod d < 0 then 1 else 0)

let timestamp (w @ local) k ns =
  let ms = floor ns 1_000_000 in
  let day = floor ms 86_400_000 in
  let t = ms - day * 86_400_000 in
  let #(year, month, date) = Civil.civil day in
  tag w k;
  if year >= 0 && year <= 9999 then begin
    reserve w 22;
    let b = w.bytes and p = w.pos in
    let yhi = year / 100 in
    put2 b p yhi;
    put2 b (p + 2) (year - yhi * 100);
    put2 b (p + 4) month;
    put2 b (p + 6) date;
    unsafe_put b (p + 8) '-';
    let s = t / 1000 in
    let ms_part = t - s * 1000 in
    let hm = s / 60 in
    let sec = s - hm * 60 in
    let hr = hm / 60 in
    let min = hm - hr * 60 in
    put2 b (p + 9) hr;
    unsafe_put b (p + 11) ':';
    put2 b (p + 12) min;
    unsafe_put b (p + 14) ':';
    put2 b (p + 15) sec;
    unsafe_put b (p + 17) '.';
    let mh = ms_part / 100 in
    unsafe_put b (p + 18) (of_code (48 + mh));
    put2 b (p + 19) (ms_part - mh * 100);
    unsafe_put b (p + 21) '\001';
    w.pos <- p + 22
  end else begin
    digits w year 4; digits w month 2; digits w date 2;
    add w '-'; digits w (t/3600000) 2; add w ':'; digits w (t/60000 mod 60) 2;
    add w ':'; digits w (t/1000 mod 60) 2; add w '.'; digits w (t mod 1000) 3; separator w
  end

(* {1 Reading} *)

(* The sum of the bytes in [start .. stop - 1], modulo 256.
   Takes four bytes at a time in two 16-bit lanes; each 4-byte word adds at most
   510 per lane, so up to 128 words (512 bytes) accumulate without carrying across
   lanes. Range [0 <= start <= stop <= size b] is checked once up front. *)
let checksum b start stop =
  if start < 0 || stop < start || stop > size b then invalid_arg "Fix: checksum out of range";
  let lanes = 0x00FF00FF in
  let total = ref 0 and i = ref start in
  while !i + 4 <= stop do
    let chunk = Int.min stop (!i + 512) - 4 in
    let acc = ref 0 in
    while !i <= chunk do
      let x = of_int32 (four b !i) in
      acc := !acc + (x land lanes) + ((x lsr 8) land lanes);
      i := !i + 4
    done;
    total := !total + (!acc land 0xFFFF) + (!acc lsr 16)
  done;
  while !i < stop do total := !total + code (unsafe_get b !i); incr i done;
  !total land 255

(* The number these digits make, or -1 if they aren't all digits, there are none
   or it doesn't fit. Caller guarantees [0 <= start <= stop <= size b]. *)
let unsigned b start stop =
  if start = stop then -1
  else
    let n = ref 0 in
    for i = start to stop-1 do
      let d = code (unsafe_get b i) - 48 in
      (* Past max_int it turns negative, and stays so. *)
      n := if d < 0 || d > 9 || !n < 0 || !n > max_int/10 then -1 else 10 * !n + d
    done;
    if !n < 0 then -1 else !n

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
type cursor = {
  m : message; mutable start : int; mutable pos : int; mutable scanned : int;
  mutable expect_data : int;
}

let cursor buf =
  { m = { buf; fields = Grow.ints 96; first = 0; stop = 0; kind = ""; seq = 0;
          sent = 0; again = false; tag_index = Array.make 256 (-1); bad = false };
    start = 0; pos = 0; scanned = 0; expect_data = 0 }

let restart c off =
  let m = c.m in
  let stop = m.stop in
  if stop > 0 then begin
    let fields = m.fields and idx = m.tag_index in
    let j = ref 0 in
    while !j < stop do
      let k = Array.unsafe_get fields !j in
      if k > 0 && k < 256 then Array.unsafe_set idx k (-1);
      j := !j + 3
    done
  end;
  c.start <- off; c.pos <- off; c.scanned <- off; c.expect_data <- 0;
  m.stop <- 0; m.bad <- false

(* Where that data stops if it starts at [start], or -1 if that is past the end of
   the message. Then one of the lengths is wrong, and where it says the data stops
   might never come. *)
let[@inline never] data_stop m start =
  let i = m.stop and f = m.fields in
  let data = unsigned m.buf (Array.unsafe_get f (i-2)) (Array.unsafe_get f (i-1)) in
  let body = unsigned m.buf (Array.unsafe_get f 4) (Array.unsafe_get f 5) in
  if data < 0 || data > longest || body > longest || start + data > Array.unsafe_get f 5 + body then -1
  else start + data

(* Read the next field, if it is all there. Caller guarantees [0 <= c.pos <= limit <= size c.m.buf]. *)
let[@zero_alloc] [@inline] read_field_unchecked c limit =
  let m = c.m and p = c.pos in
  let b = m.buf and i = m.stop in
  if p >= limit then false
  else begin
    let tag = ref 0 and at = ref p in
    let d = ref (code (unsafe_get b p) - 48) in
    while !d >= 0 && !d <= 9 && !tag < max_int / 10 do
      tag := 10 * !tag + !d;
      incr at;
      d := if !at < limit then code (unsafe_get b !at) - 48 else -1
    done;
    if !at = limit then false else
    let k = if !d = 13 then !tag else 0 in
    let start = if k = 0 then p else !at + 1 in
    let data = c.expect_data <> 0 && k = c.expect_data in
    let ds = if data then data_stop m start else -1 in
    let measured = ds >= 0 in
    let stop =
      if measured then ds
      else begin
        let s = ref (Int.max start c.scanned) in
        while !s < limit && unsafe_get b !s <> '\001' do incr s done;
        c.scanned <- !s;
        !s
      end
    in
    if stop >= limit then false else begin
      let fields =
        if i + 3 > Array.length m.fields then (
          let f = Grow.ints_keep m.fields (2 * i) ~fill:0 in
          m.fields <- f; f)
        else m.fields
      in
      let field_tag = if data && not (measured && unsafe_get b stop = '\001') then -k else k in
      Array.unsafe_set fields i field_tag;
      Array.unsafe_set fields (i + 1) start;
      Array.unsafe_set fields (i + 2) stop;
      if field_tag > 0 && field_tag < 256 then begin
        let idx = m.tag_index in
        if Array.unsafe_get idx field_tag < 0 then Array.unsafe_set idx field_tag i
      end;
      if field_tag <= 0 || start = stop then m.bad <- true;
      c.expect_data <-
        if i >= 6 && (field_tag = 90 || field_tag = 93 || field_tag = 95 || field_tag >= 212)
           && Array.unsafe_get fields 3 = 9
        then data_after field_tag
        else 0;
      m.stop <- i + 3; c.pos <- stop + 1;
      true
    end
  end

let[@zero_alloc] read_field c limit =
  if limit < 0 || limit > size c.m.buf || c.pos < 0 || c.pos > limit then
    invalid_arg "Fix: cursor out of bounds";
  read_field_unchecked c limit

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
    (match abs (Array.unsafe_get m.fields !i) with
     | 0 -> ()
     | 89 | 1527 | 1697 | 42486 | 42684 | 42982 -> found := true
     | k ->
         if data_after k > 0 || data_after (k-1) = k || data_after (k+1) = k then found := true);
    i := !i + 3
  done;
  !found

let[@inline never] skip c off =
  let lost = has_data c.m in
  restart c off;
  if lost then Lost else Damaged

(* Whether the fields up to the checksum, which starts at [p], add up. *)
let sound c p =
  let m = c.m in
  let b = m.buf and f = m.fields and i = m.stop-3 in
  i >= 9 && Array.unsafe_get f 0 = 8 && Array.unsafe_get f 3 = 9 && Array.unsafe_get f 6 = 35 &&
  (* No zeros before those tags, and three digits after this one. *)
  Array.unsafe_get f 1 = c.start+2 && Array.unsafe_get f 4 = Array.unsafe_get f 2+3 &&
  Array.unsafe_get f 7 = Array.unsafe_get f 5+4 && Array.unsafe_get f (i+1) = p+3 && c.pos = p+7 &&
  c.pos - c.start <= longest &&
  unsigned b (Array.unsafe_get f 4) (Array.unsafe_get f 5) = p - Array.unsafe_get f 5 - 1 &&
  unsigned b (p+3) (p+6) = checksum b c.start p

(* Whether a checksum of more than three digits, or without its separator, starts
   at [p]. What follows may be the next message. *)
let[@inline] overlong b p limit =
  starts b p (limit-4) "10=" &&
  unsafe_get b (p+3) <> '\001' && unsafe_get b (p+4) <> '\001' && unsafe_get b (p+5) <> '\001' &&
  unsafe_get b (p+6) <> '\001'

(* Read on until the message at [start] is whole. Data fields apart, this goes by
   separators, not by what the message says of its length: when that is wrong it
   must not swallow the message after. *)
let[@zero_alloc] rec frame_loop c b limit =
  let p = c.pos in
  if p >= limit then
    if limit - c.start >= longest then skip c (if p > c.start then p else limit) else More
  else
    let c0 = unsafe_get b p in
    if c0 = '8' && p > c.start && starts b p limit "8=FIX" then skip c p
    else if c0 = '1' && overlong b p limit then skip c (if unsafe_get b (p+6) = '8' then p+6 else p+7)
    else if not (read_field_unchecked c limit) then
      (* What starts at [p] may be the next message. *)
      if limit - c.start >= longest then skip c (if p > c.start then p else limit) else More
    else if Array.unsafe_get c.m.fields (c.m.stop - 3) = 10 then
      if sound c p then Complete else skip c c.pos
    else if c.pos - c.start >= longest then skip c c.pos
    else frame_loop c b limit

let[@zero_alloc] frame c limit =
  let b = c.m.buf in
  if limit < 0 || limit > size b || c.pos < 0 || c.pos > limit then
    invalid_arg "Fix: frame out of bounds";
  frame_loop c b limit
