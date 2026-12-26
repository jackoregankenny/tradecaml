(* Rows [0, len) are reserved in every column. Only the last row can
   still be forming. A trade belongs in full to exactly one row. *)
module Trades = Md.Trades

type threshold = Trades of int | Volume of float | Notional of float

type t = {
  threshold : threshold;
  time : Column.t;
  open_ : Column.t;
  high : Column.t;
  low : Column.t;
  close : Column.t;
  volume : Column.t;
  notional : Column.t;
  mutable counts : int array;
  mutable len : int;
  mutable seen : int;
  mutable origin : int;
  mutable forming : bool;
}

let create threshold =
  (match threshold with
   | Trades n -> if n <= 0 then invalid_arg "Trade_bars: non-positive count"
   | Volume v | Notional v ->
     if not (v > 0. && Float.is_finite v) then invalid_arg "Trade_bars: invalid threshold");
  { threshold; time = Column.create (); open_ = Column.create (); high = Column.create (); low = Column.create ();
    close = Column.create (); volume = Column.create (); notional = Column.create (); counts = [||];
    len = 0; seen = 0; origin = 0; forming = false }

let[@zero_alloc] length t = t.len
let[@inline] check t i = if i < 0 || i >= t.len then invalid_arg "Trade_bars: index out of bounds"
let[@inline] time t i = check t i; Column.get t.time i
let[@inline] open_ t i = check t i; Column.get t.open_ i
let[@inline] high t i = check t i; Column.get t.high i
let[@inline] low t i = check t i; Column.get t.low i
let[@inline] close t i = check t i; Column.get t.close i
let[@inline] volume t i = check t i; Column.get t.volume i
let[@inline] notional t i = check t i; Column.get t.notional i
let[@zero_alloc] count t i = check t i; t.counts.(i)
let[@zero_alloc] closed t i = check t i; i < t.len - 1 || not t.forming

let[@zero_alloc] start t time price =
  let i = t.len and p = Float_u.to_float price in
  let reserve c = Column.reserve c (i + 1) in
  reserve t.time; reserve t.open_; reserve t.high; reserve t.low; reserve t.close; reserve t.volume; reserve t.notional;
  let have = Array.length t.counts in
  if i = have then t.counts <- Grow.ints_keep t.counts (Grow.next ~have ~need:(i + 1)) ~fill:0;
  Column.set t.time i (Float_u.to_float time);
  Column.set t.open_ i p;
  Column.set t.high i p;
  Column.set t.low i p;
  Column.set t.volume i 0.;
  Column.set t.notional i 0.;
  t.counts.(i) <- 0;
  t.len <- i + 1

let[@zero_alloc] add t tape j =
  let p = Trades.price tape j and size = Trades.size tape j in
  if not t.forming then start t (Float_u.of_float (Trades.time tape j)) (Float_u.of_float p);
  let i = t.len - 1 in
  let v = Column.get t.volume i +. size and value = Column.get t.notional i +. (p *. size) in
  Column.set t.high i (Float.max p (Column.get t.high i));
  Column.set t.low i (Float.min p (Column.get t.low i));
  Column.set t.close i p;
  Column.set t.volume i v;
  Column.set t.notional i value;
  t.counts.(i) <- t.counts.(i) + 1;
  t.forming <- match t.threshold with
    | Trades n -> t.counts.(i) < n
    | Volume target -> v < target
    | Notional target -> value < target

let[@zero_alloc] update t tape =
  let from = if Trades.origin tape = t.origin then t.seen else 0 in
  let n = Trades.length tape in
  (* Spreads trade below zero, but negative notional would never close a bar. *)
  let least = match t.threshold with Notional _ -> 0. | Trades _ | Volume _ -> Float.neg_infinity in
  for i = from to n - 1 do
    let p = Trades.price tape i and size = Trades.size tape i in
    if not (Float.is_finite (Trades.time tape i) && Float.is_finite p && p >= least && size >= 0. && Float.is_finite (p *. size)) then
      invalid_arg "Trade_bars: invalid trade"
  done;
  if from = 0 then begin t.len <- 0; t.forming <- false end;
  for i = from to n - 1 do add t tape i done;
  t.origin <- Trades.origin tape;
  t.seen <- n
