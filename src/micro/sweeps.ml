(* All columns cover [0, len). Only the last row can grow. Its weighted
   mean is kept as an offset from the first positive-weight price, so
   small price moves survive even when a run spans many update calls. *)
module Trades = Md.Trades

type columns = {
  time : Column.t;
  size : Column.t;
  first_price : Column.t;
  last_price : Column.t;
  vwap : Column.t;
  prints : Column.t;
  side : Column.t;
}

type average = { mutable base : float; mutable mean : float }

type t = {
  gap : float;
  cols : columns;
  mutable len : int;
  mutable origin : int;
  mutable seen : int;
  mutable first_edit : int;
  avg : average;
}

let create ?(gap = 0.) () =
  if not (gap >= 0. && Float.is_finite gap) then invalid_arg "Sweeps: invalid gap";
  let cols = { time = Column.create (); size = Column.create (); first_price = Column.create ();
               last_price = Column.create (); vwap = Column.create (); prints = Column.create ();
               side = Column.create () } in
  { gap; cols; len = 0; origin = 0; seen = 0; first_edit = max_int; avg = { base = 0.; mean = 0. } }

let[@zero_alloc] length t = t.len
let[@zero_alloc] first_edit t = t.first_edit
let[@zero_alloc] columns t = t.cols
let[@inline] read t c i =
  if i < 0 || i >= t.len then invalid_arg "Sweeps: index out of bounds";
  Column.get c i

let[@inline] time t i = read t t.cols.time i
let[@inline] size t i = read t t.cols.size i
let[@inline] first_price t i = read t t.cols.first_price i
let[@inline] last_price t i = read t t.cols.last_price i
let[@inline] vwap t i = read t t.cols.vwap i
let[@zero_alloc] prints t i = int_of_float (read t t.cols.prints i)
let[@zero_alloc] side t i =
  let x = read t t.cols.side i in
  if x > 0. then Trades.Buy else if x < 0. then Sell else Unknown

let[@zero_alloc] start t tape j =
  let c = t.cols and i = t.len in
  let reserve col = Column.reserve col (i + 1) in
  reserve c.time; reserve c.size; reserve c.first_price; reserve c.last_price;
  reserve c.vwap; reserve c.prints; reserve c.side;
  Column.set c.time i (Trades.time tape j);
  Column.set c.first_price i (Trades.price tape j);
  Column.set c.side i (match Trades.side tape j with Buy -> 1. | Sell -> -1. | Unknown -> 0.);
  Column.set c.size i 0.;
  Column.set c.prints i 0.;
  Column.set c.vwap i Float.nan;
  t.len <- i + 1

let[@zero_alloc] add t tape j =
  let continues =
    j > 0 && Trades.time tape j -. Trades.time tape (j - 1) <= t.gap &&
    match Trades.side tape j, Trades.side tape (j - 1) with
    | Buy, Buy | Sell, Sell | Unknown, Unknown -> true
    | _ -> false
  in
  if not continues then start t tape j;
  let c = t.cols and i = t.len - 1 in
  let price = Trades.price tape j and size = Trades.size tape j in
  Column.set c.last_price i price;
  Column.set c.prints i (Column.get c.prints i +. 1.);
  if size > 0. then begin
    let a = t.avg and weight = Column.get c.size i in
    let total = weight +. size in
    if weight = 0. then begin a.base <- price; a.mean <- 0. end
    else a.mean <- a.mean +. (size /. total *. ((price -. a.base) -. a.mean));
    Column.set c.size i total;
    Column.set c.vwap i (a.base +. a.mean)
  end

let[@zero_alloc] update t tape =
  let n = Trades.length tape and origin = Trades.origin tape in
  let from = if origin = t.origin then t.seen else 0 in
  for j = from to n - 1 do
    let size = Trades.size tape j in
    if not (Float.is_finite (Trades.time tape j) && Float.is_finite (Trades.price tape j)
            && size >= 0. && Float.is_finite size) then invalid_arg "Sweeps: invalid trade"
  done;
  if from = 0 then t.len <- 0;
  if from = n then t.first_edit <- max_int
  else begin
    add t tape from;
    t.first_edit <- t.len - 1;
    for j = from + 1 to n - 1 do add t tape j done
  end;
  t.origin <- origin;
  t.seen <- n
