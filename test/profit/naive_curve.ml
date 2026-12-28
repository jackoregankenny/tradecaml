(* Keep a copy of every row. Each question starts again from the raw rows. *)
type row = { time : float; values : float array; total : float }
type t = { parts : int; rows : row Dynarray.t }
type range = #{ low : float#; high : float# }
type fall = #{ drop : float#; peak : int; trough : int; back : int }
type spell = #{ from : int; until : int; over : bool }

let create ~parts = { parts; rows = Dynarray.create () }
let length t = Dynarray.length t.rows
let record t ~time values =
  assert (Array.length values = t.parts);
  Dynarray.add_last t.rows { time; values = Array.copy values; total = Array.fold_left ( +. ) 0. values }

let time t i = (Dynarray.get t.rows i).time
let total t i = (Dynarray.get t.rows i).total
let part t ~part i = (Dynarray.get t.rows i).values.(part)

let row_at t ~time:at =
  let row = ref (length t - 1) in
  while !row >= 0 && time t !row > at do decr row done;
  !row

let range t ~first ~last =
  let low = ref infinity and high = ref neg_infinity in
  for i = first to last do
    let v = total t i in
    if v < !low then low := v;
    if v > !high then high := v
  done;
  #{ low = Float_u.of_float !low; high = Float_u.of_float !high }

let worst_fall t ~first ~last =
  let v i = total t i in
  let high = ref first and drop = ref 0. and peak = ref first and trough = ref first in
  for i = first to last do
    if v i >= v !high then high := i;
    if v !high -. v i > !drop then begin
      drop := v !high -. v i;
      peak := !high;
      trough := i
    end
  done;
  let back = ref !trough in
  while !back <= last && v !back < v !peak do incr back done;
  #{ drop = Float_u.of_float !drop; peak = !peak; trough = !trough; back = (if !back > last then -1 else !back) }

let longest_below t ~first ~last =
  let v i = total t i and clock i = time t i in
  let high = ref first and longest = ref neg_infinity in
  let from = ref first and until = ref first and over = ref true in
  let spell i ~ended =
    if clock i -. clock !high > !longest then begin
      longest := clock i -. clock !high;
      from := !high;
      until := i;
      over := ended
    end
  in
  for i = first + 1 to last do
    if v i >= v !high then begin
      if i > !high + 1 then spell i ~ended:true;
      high := i
    end
  done;
  if !high < last then spell last ~ended:false;
  #{ from = !from; until = !until; over = !over }
