type writer = { mutable bytes : bytes; mutable pos : int }
type message = {
  mutable buf : bytes; mutable fields : int array; mutable first : int; mutable stop : int;
  mutable kind : string; mutable seq : int; mutable sent : int; mutable again : bool;
}

open Pure
module Grow = Colstore.Grow

(* As in Pure: only read the arguments. Initialise every byte before use. *)
external get : bytes -> int -> char @@ stateless = "%bytes_safe_get"
external put : bytes -> int -> char -> unit @@ stateless = "%bytes_safe_set"
external size : bytes -> int @@ stateless = "%bytes_length"
external length : string -> int @@ stateless = "%string_length"
external at : string -> int -> char @@ stateless = "%string_safe_get"
external code : char -> int @@ stateless = "%identity"
external allocate : int -> bytes @@ stateless = "caml_create_bytes"
external freeze : bytes -> string @@ stateless = "%bytes_to_string"

let copy b i n log =
  let dst = allocate n in
  for j = 0 to n - 1 do
    let c = get b (i+j) in put dst j (if log && c = '\001' then '|' else c)
  done;
  freeze dst

(* Each triple is a tag and the two ends of its value. *)
let rec find (m : message @ local) k i =
  if i >= m.stop then -1 else if m.fields.(i) = k then i else find m k (i+3)

let rec matches b i s j =
  j < 0 || (get b (i+j) = at s j && matches b i s (j-1))

let check s =
  if length s = 0 then invalid_arg "FIX: empty value";
  for i = 0 to length s - 1 do
    if at s i = '\001' then invalid_arg "FIX: separator in value"
  done

let check_tag = function
  | 8 | 9 | 10 | 34 | 35 | 43 | 49 | 52 | 56 | 122 -> invalid_arg "FIX: session tag"
  | n -> if n < 1 then invalid_arg "FIX: bad tag"

let places n = if n < 0 || n > 18 then invalid_arg "FIX: decimal places"

let month_days y = function
  | 2 -> if y mod 4 = 0 && (y mod 100 <> 0 || y mod 400 = 0) then 29 else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

let january year =
  let y = year - 1 in 365 * y + y / 4 - y / 100 + y / 400 - 719162

let[@zero_alloc assume] [@inline never] grow (w : writer @ local) need =
  let n = Grow.next ~have:(size w.bytes) ~need in
  let b = allocate n in
  for i = 0 to n - 1 do put b i (if i < w.pos then get w.bytes i else '\000') done;
  w.bytes <- b

let reserve (w : writer @ local) n = if w.pos + n > size w.bytes then grow w (w.pos+n)
let add (w : writer @ local) c = reserve w 1; put w.bytes w.pos c; w.pos <- w.pos + 1
let finish (w @ local) = add w '\001'
let text (w @ local) s =
  reserve w (length s);
  for i = 0 to length s - 1 do put w.bytes (w.pos+i) (at s i) done;
  w.pos <- w.pos + length s

(* Keep the sign until the last digit, even for min_int. *)
let rec digits (w @ local) n width =
  if width > 1 || n <= -10 || n >= 10 then digits w (n/10) (width-1);
  add w (at "0123456789" (abs (n mod 10)))

let number (w @ local) n = if n < 0 then add w '-'; digits w n 1
let tag (w @ local) n = digits w n 1; add w '='
let integer (w @ local) k n = tag w k; number w n; finish w
let field (w @ local) k s = tag w k; text w s; finish w

let floor n d = n / d - (if n mod d < 0 then 1 else 0)
let timestamp (w @ local) k ns =
  let ms = floor ns 1_000_000 in
  let day = floor ms 86_400_000 in
  let t = ms - day * 86_400_000 in
  let y = 1970 + floor (4 * day) 1461 in
  let y = if january y > day then y-1 else if january (y+1) <= day then y+1 else y in
  let m = ref 1 and d = ref (day - january y + 1) in
  while !d > month_days y !m do d := !d - month_days y !m; incr m done;
  tag w k; digits w y 4; digits w !m 2; digits w !d 2;
  add w '-'; digits w (t/3600000) 2; add w ':'; digits w (t/60000 mod 60) 2;
  add w ':'; digits w (t/1000 mod 60) 2; add w '.'; digits w (t mod 1000) 3; finish w

let checksum b start stop =
  let sum = ref 0 in
  for i = start to stop-1 do sum := !sum + code (get b i) done;
  !sum land 255

let unsigned b a z =
  let n = ref 0 in
  for i = a to z-1 do
    let d = code (get b i) - 48 in
    n := if d < 0 || d > 9 || !n < 0 || !n > (max_int-d)/10 then -1 else 10 * !n + d
  done;
  if z = a then -1 else !n

let data_tag = function
  | 93 -> 89 | 1525 -> 1527 | 1678 -> 1697
  | 2372 | 2494 | 2522 | 2802 | 2809 | 2815 as k -> k-1
  | 90 | 95 | 212 | 348 | 350 | 352 | 354 | 356 | 358 | 360 | 362 | 364 | 445 | 618 | 621
  | 1184 | 1277 | 1280 | 1282 | 1397 | 1401 | 1403 | 1468 | 1578 | 1620 | 1664 | 1733
  | 1734 | 1736 | 1749 | 1871 | 1874 | 2070 | 2072 | 2074 | 2076 | 2111 | 2179 | 2287
  | 2351 | 2481 | 2637 | 2651 | 2665 | 2715 | 2718 | 2721 | 2797 | 40004 | 40008
  | 40978 | 40980 | 40982 | 40984 | 40986 | 40988 | 41083 | 41101 | 41107 | 41256
  | 41320 | 41324 | 41458 | 41476 | 41482 | 41653 | 41710 | 41806 | 41811 | 41873
  | 41969 | 42025 | 42171 | 42451 | 42652 | 42947 as k -> k+1
  | _ -> 0

type cursor = { m : message; mutable start : int; mutable pos : int; mutable eq : int; mutable scan : int }
let cursor buf =
  { m = { buf; fields = Grow.ints 96; first = 0; stop = 0; kind = ""; seq = 0;
          sent = 0; again = false }; start = 0; pos = 0; eq = 0; scan = 0 }

let reset c off = c.start <- off; c.pos <- off; c.eq <- off; c.scan <- off; c.m.stop <- 0

(* Advance by fields, independently of BodyLength. Only a matching length
   and data tag may hide a separator or the start of another message. *)
let[@zero_alloc] read_field c limit =
  let m = c.m and p = c.pos in
  let b = m.buf and i = m.stop in
  let eq = ref (Int.max p c.eq) in
  while !eq < limit && get b !eq <> '=' && get b !eq <> '\001' do incr eq done;
  c.eq <- !eq;
  if !eq = limit then false else
  let k = if get b !eq = '=' then Int.max 0 (unsigned b p !eq) else 0 in
  let a = if k = 0 then p else !eq+1 in
  let n = if i > 0 && k > 0 && data_tag m.fields.(i-3) = k
    then unsigned b m.fields.(i-2) m.fields.(i-1) else -1 in
  let z = ref (Int.max a c.scan) in
  if n >= 0 && n <= 1_000_000 then z := a+n
  else while !z < limit && get b !z <> '\001' do incr z done;
  c.scan <- !z;
  if !z >= limit then false else begin
    if i+3 > Array.length m.fields then m.fields <- Grow.ints_keep m.fields (2*i) ~fill:0;
    m.fields.(i) <- (if get b !z = '\001' then k else -1);
    m.fields.(i+1) <- a; m.fields.(i+2) <- !z;
    m.stop <- i+3; c.pos <- !z+1; true
  end

type frame = More | Damaged | Complete

let[@zero_alloc] rec frame c limit =
  let m = c.m and p = c.pos in
  let b = m.buf and i = m.stop in
  if i > 0 && p+5 <= limit && matches b p "8=FIX" 4 then (reset c p; Damaged)
  else if p+7 <= limit && matches b p "10=" 2 && get b (p+6) <> '\001' &&
          get b (p+3) <> '\001' && get b (p+4) <> '\001' && get b (p+5) <> '\001'
  then (reset c (if get b (p+6) = '8' then p+6 else p+7); Damaged)
  else if not (read_field c limit) then
    if limit - c.start >= 1_000_000 then (reset c limit; Damaged) else More
  else if m.fields.(i) = 10 then begin
    let f = m.fields in
    if i >= 9 && f.(0) = 8 && f.(3) = 9 && f.(6) = 35 &&
       f.(1) = c.start+2 && f.(4) = f.(2)+3 && f.(7) = f.(5)+4 &&
       c.pos - c.start <= 1_000_000 && c.pos - p = 7 && f.(i+1) = p+3 &&
       unsigned b f.(4) f.(5) = p - f.(5) - 1 &&
       unsigned b (p+3) (p+6) = checksum b c.start p then Complete
    else (reset c c.pos; Damaged)
  end else if c.pos - c.start >= 1_000_000 then
    (reset c c.pos; Damaged)
  else frame c limit
