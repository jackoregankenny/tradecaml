open Pure
open Wire

type t = message
exception Invalid of { tag : int; reason : int }
let invalid tag reason = raise (Invalid { tag; reason })

let[@zero_alloc] kind (m : t @ local) = m.kind
let[@zero_alloc] seq (m : t @ local) = m.seq
let[@zero_alloc] sent (m : t @ local) = m.sent
let[@zero_alloc] again (m : t @ local) = m.again

let[@zero_alloc] has (m @ local) k = find m k m.first >= 0
let[@inline] bounds (m @ local) k =
  let i = find m k m.first in
  if i < 0 then invalid k 1;
  #(Array.unsafe_get m.fields (i+1), Array.unsafe_get m.fields (i+2))

let[@zero_alloc] is (m @ local) k s =
  let i = find m k m.first in
  i >= 0 &&
  let a = Array.unsafe_get m.fields (i+1) and b = Array.unsafe_get m.fields (i+2) in
  b - a = length s && matches m.buf a s (length s)

let string (m @ local) k = let #(a,b) = bounds m k in copy m.buf a (b-a) false
let[@zero_alloc] char (m @ local) k =
  let #(a,b) = bounds m k in if b-a <> 1 then invalid k 6; unsafe_get m.buf a

let[@zero_alloc] bool (m @ local) k =
  match char m k with 'Y' -> true | 'N' -> false | _ -> invalid k 6

(* Callers guarantee [0 <= i < size buf] from [m.fields] bounds. *)
let[@inline] digit buf k i =
  let d = code (unsafe_get buf i) - 48 in if d < 0 || d > 9 then invalid k 6; d

(* Build the number up below 0, where there is room for min_int. *)
let[@inline] append k n d =
  if n < min_int / 10 || n * 10 < min_int + d then invalid k 5;
  n * 10 - d

let[@inline never] decimal_slow buf k a b p =
  let neg = unsafe_get buf a = '-' in
  let start = if neg then a+1 else a in
  let n = ref 0 and point = ref false and left = ref p in
  for i = start to b-1 do
    if p >= 0 && not !point && unsafe_get buf i = '.' then point := true
    else begin
      let d = digit buf k i in
      if !point && !left = 0 then (if d <> 0 then invalid k 5)
      else (n := append k !n d; if !point then decr left)
    end
  done;
  if start = b || (!point && start+1 = b) then invalid k 6;
  for _ = 1 to !left do n := append k !n 0 done;
  if neg then !n else if !n = min_int then invalid k 5 else - !n

(* Up to 18 digits fit in a 63-bit [int] without overflow. *)
let[@zero_alloc] int (m @ local) k =
  let #(a,b) = bounds m k in
  let buf = m.buf in
  if a = b then invalid k 6;
  let neg = unsafe_get buf a = '-' in
  let start = if neg then a + 1 else a in
  let len = b - start in
  if len = 0 then invalid k 6
  else if len <= 18 then begin
    let n = ref 0 in
    for i = start to b - 1 do
      n := !n * 10 + digit buf k i
    done;
    if neg then - !n else !n
  end else decimal_slow buf k a b (-1)

let[@zero_alloc] scaled (m @ local) k ~places:p =
  check_places p;
  let #(a,b) = bounds m k in
  let buf = m.buf in
  if a = b then invalid k 6;
  let neg = unsafe_get buf a = '-' in
  let start = if neg then a + 1 else a in
  let len = b - start in
  if len > 0 && len + p <= 18 then begin
    let i = ref start and n = ref 0 and point = ref false and left = ref p in
    while !i < b do
      let ch = unsafe_get buf !i in
      if not !point && ch = '.' then begin
        if len = 1 then invalid k 6;
        point := true
      end else begin
        let d = code ch - 48 in
        if d < 0 || d > 9 then invalid k 6;
        if !point then begin
          if !left = 0 then (if d <> 0 then invalid k 5)
          else (n := !n * 10 + d; decr left)
        end else n := !n * 10 + d
      end;
      incr i
    done;
    let res = !n * pow10 !left in
    if neg then -res else res
  end else decimal_slow buf k a b p

let[@zero_alloc] time (m @ local) k =
  let #(a,b) = bounds m k in
  let n = b-a and buf = m.buf in
  if n < 17 || n > 27 || unsafe_get buf (a+8) <> '-' || unsafe_get buf (a+11) <> ':' ||
     unsafe_get buf (a+14) <> ':' || (n <> 17 && (n = 18 || unsafe_get buf (a+17) <> '.'))
  then invalid k 6;
  let[@inline] two i = 10 * digit buf k (a+i) + digit buf k (a+i+1) in
  let y = two 0 * 100 + two 2 and month = two 4 and d = two 6 in
  let h = two 9 and minute = two 12 and sec = two 15 in
  let dim =
    match month with
    | 2 -> if (y land 3 = 0 && y mod 100 <> 0) || y mod 400 = 0 then 29 else 28
    | 4 | 6 | 9 | 11 -> 30
    | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
    | _ -> 0
  in
  if d < 1 || d > dim || h > 23 || minute > 59 || sec > 60 then invalid k 6;
  let y' = if month <= 2 then y - 1 else y in
  let era = (if y' >= 0 then y' else y' - 399) / 400 in
  let yoe = y' - (era * 400) in
  let doy = ((((153 * ((month + 9) mod 12)) + 2) / 5) + d) - 1 in
  let day = (era * 146097) + (yoe * 365) + (yoe / 4) - (yoe / 100) + doy - 719468 in
  let ns =
    if n = 21 then
      (digit buf k (a+18) * 100 + digit buf k (a+19) * 10 + digit buf k (a+20)) * 1_000_000
    else if n = 17 then 0
    else begin
      let acc = ref 0 in
      for i = 18 to n - 1 do acc := !acc * 10 + digit buf k (a+i) done;
      !acc * pow10 (27 - n)
    end
  in
  let s = day * 86400 + h*3600 + minute*60 + sec in
  let billion = 1_000_000_000 in
  if s > max_int / billion || (s = max_int / billion && ns > max_int mod billion)
     || s < min_int / billion - 1 ||
     (s = min_int / billion - 1 && ns < billion + min_int mod billion) then invalid k 5;
  s * billion + ns

(* An entry starts at each [tags.(0)], and runs on for as long as the fields are
   in [tags]. *)
let group (m : t @ local) k ~tags (f @ local) =
  let rec member x j = j < Array.length tags && (tags.(j) = x || member x (j+1)) in
  let i = find m k m.first in
  if i >= 0 then begin
    let count = int m k and pos = ref (i+3) and seen = ref 0 in
    while !pos < m.stop && Array.length tags > 0 && Array.unsafe_get m.fields !pos = tags.(0) do
      let first = !pos in
      pos := !pos + 3;
      while !pos < m.stop && member (Array.unsafe_get m.fields !pos) 1 do pos := !pos + 3 done;
      incr seen;
      if !seen > count then invalid k 16;
      f (stack_ { m with first; stop = !pos })
    done;
    if !seen <> count then invalid k 16
  end

(* From the start of the first field, whose value [fields] points at. *)
let to_string (m : t @ local) =
  let a = ref m.fields.(m.first+1) in
  while !a > 0 && unsafe_get m.buf (!a-1) <> '\001' do decr a done;
  copy m.buf !a (m.fields.(m.stop-1) + 1 - !a) true
