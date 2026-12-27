open Pure

(* Volume-weighted Welford. [mean] is an offset from the first price
   with positive weight: tiny updates then survive even on a large base.
   [m2] is the weighted sum of squared deviations, not the variance. *)
module Trades = Md.Trades

type moments = { mutable base : float; mutable mean : float; mutable weight : float; mutable m2 : float }
type t = { sums : moments; mutable anchor : float; mutable seen : int; mutable origin : int }

let check_anchor anchor =
  if not (Float.is_finite anchor) then invalid_arg "Vwap: non-finite anchor"

let create ~anchor =
  check_anchor anchor;
  { sums = { base = 0.; mean = 0.; weight = 0.; m2 = 0. }; anchor; seen = 0; origin = 0 }

let volume t = t.sums.weight
let price t = if Float.(t.sums.weight = 0.) then Float.nan else t.sums.base +. t.sums.mean
let stdev t = if Float.(t.sums.weight = 0.) then Float.nan else Float.sqrt (t.sums.m2 /. t.sums.weight)

let[@zero_alloc] add s price size =
  let p = Float_u.to_float price and w = Float_u.to_float size in
  if Float.(w > 0.) then begin
    if Float.(s.weight = 0.) then s.base <- p;
    let d = (p -. s.base) -. s.mean and total = s.weight +. w in
    (* Merge a point mass. Using the old weight avoids subtracting two
       nearly equal prices when the new trade dominates. *)
    s.m2 <- s.m2 +. (w *. (s.weight /. total) *. d *. d);
    s.mean <- s.mean +. (w /. total *. d);
    s.weight <- total
  end

let[@zero_alloc] compute t tape ~from ~reset =
  let n = Trades.length tape in
  for i = from to n - 1 do
    let size = Trades.size tape i in
    if not (Float.is_finite (Trades.time tape i) && Float.is_finite (Trades.price tape i)
            && Float.(size >= 0. && is_finite size)) then invalid_arg "Vwap: invalid trade"
  done;
  let s = t.sums in
  if reset then begin
    s.weight <- 0.;
    s.mean <- 0.;
    s.m2 <- 0.
  end;
  for i = from to n - 1 do
    add s (Float_u.of_float (Trades.price tape i)) (Float_u.of_float (Trades.size tape i))
  done;
  t.origin <- Trades.origin tape;
  t.seen <- n

let[@zero_alloc] update t tape =
  if Trades.origin tape <> t.origin then
    compute t tape ~from:(Trades.lower_bound tape (Float_u.of_float t.anchor)) ~reset:true
  else begin
    let from = ref t.seen in
    while !from < Trades.length tape && Float.(Trades.time tape !from < t.anchor) do incr from done;
    compute t tape ~from:!from ~reset:false
  end

let rebuild ?anchor t tape =
  let anchor = match anchor with Some a -> a | None -> t.anchor in
  check_anchor anchor;
  compute t tape ~from:(Trades.lower_bound tape (Float_u.of_float anchor)) ~reset:true;
  t.anchor <- anchor
