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
let bounds (m @ local) k =
  let i = find m k m.first in
  if i < 0 then invalid k 1;
  #(m.fields.(i+1), m.fields.(i+2))

let[@zero_alloc] is (m @ local) k s =
  let i = find m k m.first in
  i >= 0 && m.fields.(i+2) - m.fields.(i+1) = length s &&
  matches m.buf m.fields.(i+1) s (length s)

let string (m @ local) k = let #(a,b) = bounds m k in copy m.buf a (b-a) false
let[@zero_alloc] char (m @ local) k =
  let #(a,b) = bounds m k in if b-a <> 1 then invalid k 6; get m.buf a

let[@zero_alloc] bool (m @ local) k =
  match char m k with 'Y' -> true | 'N' -> false | _ -> invalid k 6

let digit buf k i =
  let d = code (get buf i) - 48 in if d < 0 || d > 9 then invalid k 6; d

(* Build the number up below 0, where there is room for min_int. *)
let append k n d =
  if n < min_int / 10 || n * 10 < min_int + d then invalid k 5;
  n * 10 - d

(* A number with up to [p] digits after a point, times 10^[p]. No point if [p] < 0. *)
let decimal (m @ local) k p =
  let #(a,b) = bounds m k in
  let neg = get m.buf a = '-' in
  let start = if neg then a+1 else a in
  let n = ref 0 and point = ref false and left = ref p in
  for i = start to b-1 do
    if p >= 0 && not !point && get m.buf i = '.' then point := true
    else begin
      let d = digit m.buf k i in
      if !point && !left = 0 then (if d <> 0 then invalid k 5)
      else (n := append k !n d; if !point then decr left)
    end
  done;
  if start = b || (!point && start+1 = b) then invalid k 6;
  for _ = 1 to !left do n := append k !n 0 done;
  if neg then !n else if !n = min_int then invalid k 5 else - !n

let[@zero_alloc] int (m @ local) k = decimal m k (-1)
let[@zero_alloc] scaled (m @ local) k ~places:p = check_places p; decimal m k p

let[@zero_alloc] time (m @ local) k =
  let #(a,b) = bounds m k in
  let n = b-a and buf = m.buf in
  if n < 17 || n > 27 || get buf (a+8) <> '-' || get buf (a+11) <> ':' ||
     get buf (a+14) <> ':' || (n <> 17 && (n = 18 || get buf (a+17) <> '.'))
  then invalid k 6;
  let two i = 10 * digit buf k (a+i) + digit buf k (a+i+1) in
  let y = two 0 * 100 + two 2 and month = two 4 and d = two 6 in
  let h = two 9 and minute = two 12 and sec = two 15 in
  if month < 1 || month > 12 || d < 1 || d > month_days y month ||
     h > 23 || minute > 59 || sec > 60 then invalid k 6;
  let day = ref (january y + d - 1) and ns = ref 0 in
  for i = 1 to month-1 do day := !day + month_days y i done;
  for i = 18 to 26 do ns := !ns * 10 + (if i < n then digit buf k (a+i) else 0) done;
  let s = !day * 86400 + h*3600 + minute*60 + sec in
  let billion = 1_000_000_000 in
  if s > max_int / billion || (s = max_int / billion && !ns > max_int mod billion)
     || s < min_int / billion - 1 ||
     (s = min_int / billion - 1 && !ns < billion + min_int mod billion) then invalid k 5;
  s * billion + !ns

(* An entry starts at each [tags.(0)], and runs on for as long as the fields are
   in [tags]. *)
let group (m : t @ local) k ~tags (f @ local) =
  let rec member x j = j < Array.length tags && (tags.(j) = x || member x (j+1)) in
  let i = find m k m.first in
  if i >= 0 then begin
    let count = int m k and pos = ref (i+3) and seen = ref 0 in
    while !pos < m.stop && Array.length tags > 0 && m.fields.(!pos) = tags.(0) do
      let first = !pos in
      pos := !pos + 3;
      while !pos < m.stop && member m.fields.(!pos) 1 do pos := !pos + 3 done;
      incr seen;
      if !seen > count then invalid k 16;
      f (stack_ { m with first; stop = !pos })
    done;
    if !seen <> count then invalid k 16
  end

(* From the start of the first field, whose value [fields] points at. *)
let to_string (m : t @ local) =
  let a = ref m.fields.(m.first+1) in
  while !a > 0 && get m.buf (!a-1) <> '\001' do decr a done;
  copy m.buf !a (m.fields.(m.stop-1) + 1 - !a) true
