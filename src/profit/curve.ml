(* The simple version: every question walks the whole stretch. It allocates, so its
   checks are switched off. *)

type t = { parts : Column.t array; times : Column.t; totals : Column.t; mutable length : int }
type range = #{ low : float#; high : float# }
type fall = #{ drop : float#; peak : int; trough : int; back : int }
type spell = #{ from : int; until : int; over : bool }

let create ~parts =
  if parts < 1 || parts > 255 then invalid_arg "Curve.create: need 1 to 255 parts";
  { parts = Array.init parts (fun _ -> Column.create ()); times = Column.create (); totals = Column.create (); length = 0 }

let parts t = Array.length t.parts
let length t = t.length

let[@zero_alloc assume] record t ~time values =
  if Array.length values <> parts t then invalid_arg "Curve.record: one number per part";
  let total = Array.fold_left ( +. ) 0. values in
  if not (Array.for_all (fun v -> Float.abs v <= 1e100) values && Float.abs total <= 1e100) then
    invalid_arg "Curve.record: profit out of range";
  if not (Float.is_finite time) then invalid_arg "Curve.record: time out of range";
  let i = t.length in
  if i = max_int then invalid_arg "Curve.record: full";
  if i > 0 && time < Column.get t.times (i - 1) then invalid_arg "Curve.record: time went backwards";
  let put column v =
    Column.reserve column (i + 1);
    Column.set column i v
  in
  put t.times time;
  put t.totals total;
  Array.iteri (fun p column -> put column values.(p)) t.parts;
  t.length <- i + 1

let read t column row =
  if row < 0 || row >= t.length then invalid_arg "Curve: no such row";
  Float_u.of_float (Column.get column row)

let time t row = read t t.times row
let total t row = read t t.totals row

let part t ~part row =
  if part < 0 || part >= parts t then invalid_arg "Curve.part: no such part";
  read t t.parts.(part) row

let[@zero_alloc assume] row_at t ~time =
  if Float.is_nan time then invalid_arg "Curve.row_at: NaN";
  let row = ref (t.length - 1) in
  while !row >= 0 && Column.get t.times !row > time do decr row done;
  !row

let check t first last = if first < 0 || last < first || last >= t.length then invalid_arg "Curve: no such stretch"

let[@zero_alloc assume] range t ~first ~last =
  check t first last;
  let low = ref infinity and high = ref neg_infinity in
  for i = first to last do
    let v = Column.get t.totals i in
    if v < !low then low := v;
    if v > !high then high := v
  done;
  #{ low = Float_u.of_float !low; high = Float_u.of_float !high }

let[@zero_alloc assume] worst_fall t ~first ~last =
  check t first last;
  let v i = Column.get t.totals i in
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

let[@zero_alloc assume] longest_below t ~first ~last =
  check t first last;
  let v i = Column.get t.totals i and clock i = Column.get t.times i in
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
