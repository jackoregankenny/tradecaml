open Pure

(* Per horizon, targets are ordered. Rows [0, fixed) have a final result
   in [values]. Rows [fixed, reached) target exactly the latest mid time.
   Another mid there can reprice all of them. Keep their sums relative to
   one reference price, so changing the mid costs O(1), even for a sweep.
   Once time advances, visit those rows once more to fix their results.
   All later rows are pending and need no storage yet. *)

module Trades = Md.Trades

type sums = { mutable total : float; mutable weighted : float; mutable size : float; mutable reference : float }
type stats = { mutable count : int; sums : sums }
type side = { final : stats; live : stats }

type horizon = {
  seconds : float;
  cursor : Asof.t;
  values : Column.t;
  buy : side;
  sell : side;
  mutable fixed : int;
  mutable reached : int;
}

type quote = { mutable time : float; mutable mid : float }
type t = { fills : Trades.t; horizons : horizon array; quote : quote; mutable n : int }

let stats () = { count = 0; sums = { total = 0.; weighted = 0.; size = 0.; reference = 0. } }
let side () = { final = stats (); live = stats () }

let horizon seconds =
  if not Float.(seconds >= 0. && is_finite seconds) then invalid_arg "Markout.create: invalid horizon";
  { seconds; cursor = Asof.create (); values = Column.create (); buy = side (); sell = side (); fixed = 0; reached = 0 }

let create ~horizons =
  if Array.length horizons = 0 then invalid_arg "Markout.create: no horizons";
  { fills = Trades.create (); horizons = Array.map horizon horizons;
    quote = { time = neg_infinity; mid = nan }; n = 0 }

let[@zero_alloc] length t = Trades.length t.fills

let[@zero_alloc] [@inline always] add t ~time ~price ~size ~side =
  if length t = max_int || not Float.(is_finite time && is_finite price && is_finite size && size > 0.)
  then invalid_arg "Markout.add: invalid fill";
  Trades.append t.fills ~time ~price ~size ~side

let[@inline] by_side h = function Trades.Buy -> h.buy | Sell -> h.sell | Unknown -> assert false

let[@inline] move side price mid =
  match side with Trades.Buy -> mid -. price | Sell -> price -. mid | Unknown -> nan

let[@inline] accumulate s size x =
  let a = s.sums in
  s.count <- s.count + 1;
  a.total <- a.total +. x;
  a.weighted <- a.weighted +. (size *. x);
  a.size <- a.size +. size

let[@inline] clear s =
  s.count <- 0;
  s.sums.total <- 0.;
  s.sums.weighted <- 0.;
  s.sums.size <- 0.

let[@zero_alloc] fix fills h times mids n target =
  let i = h.fixed and j = Asof.find h.cursor times ~n target in
  let side = Trades.side fills i in
  let mid = if j < 0 then nan else Column.get mids j in
  let x = move side (Trades.price fills i) mid in
  Column.reserve h.values (i + 1);
  Column.set h.values i x;
  if not (Float.is_nan x) then begin
    let s = by_side h side in
    accumulate s.final (Trades.size fills i) x
  end;
  h.fixed <- i + 1;
  h.reached <- i + 1

let[@zero_alloc] reach fills h =
  let i = h.reached in
  (match Trades.side fills i with
   | Unknown -> ()
   | (Buy | Sell) as side ->
     let s = (by_side h side).live in
     let price = Trades.price fills i in
     if s.count = 0 then s.sums.reference <- price;
     accumulate s (Trades.size fills i) (move side price s.sums.reference));
  h.reached <- i + 1

let[@zero_alloc] resolve t ~times ~mids ~n =
  if n < t.n then invalid_arg "Markout.resolve: invalid length";
  if n > 0 then begin
    let time = Column.get times (n - 1) in
    for k = 0 to Array.length t.horizons - 1 do
      let h = t.horizons.(k) in
      if Float.(time > t.quote.time) && h.reached > h.fixed then begin
        clear h.buy.live;
        clear h.sell.live;
        h.reached <- h.fixed
      end;
      while h.reached < length t && Float.(Trades.time t.fills h.reached +. h.seconds <= time) do
        let target = Trades.time t.fills h.reached +. h.seconds in
        if Float.(target = time) then reach t.fills h
        else fix t.fills h times mids n (Float_u.of_float target)
      done
    done;
    t.quote.time <- time;
    t.quote.mid <- Column.get mids (n - 1);
    t.n <- n
  end

let[@zero_alloc] get t ~fill ~horizon =
  let h = t.horizons.(horizon) in
  if fill < 0 || fill >= length t then invalid_arg "Markout.get: invalid fill";
  Float_u.of_float
    (if fill < h.fixed then Column.get h.values fill
     else if fill < h.reached then move (Trades.side t.fills fill) (Trades.price t.fills fill) t.quote.mid
     else nan)

let[@zero_alloc] count t ~side ~horizon =
  let h = t.horizons.(horizon) in
  match side with
  | Trades.Unknown -> 0
  | Buy | Sell ->
    let s = by_side h side in
    s.final.count + (if Float.is_nan t.quote.mid then 0 else s.live.count)

let[@zero_alloc] average t side horizon weighted =
  let h = t.horizons.(horizon) in
  match side with
  | Trades.Unknown -> Float_u.of_float nan
  | Buy | Sell ->
    let s = by_side h side in
    let a = s.final.sums and b = s.live.sums in
    let total = if weighted then a.weighted else a.total in
    let weight = if weighted then a.size else float_of_int s.final.count in
    if s.live.count = 0 || Float.is_nan t.quote.mid then Float_u.of_float (total /. weight)
    else begin
      let w = if weighted then b.size else float_of_int s.live.count in
      let x = if weighted then b.weighted else b.total in
      let offset = move side b.reference t.quote.mid in
      Float_u.of_float ((total +. x +. (w *. offset)) /. (weight +. w))
    end

let[@zero_alloc] mean t ~side ~horizon = average t side horizon false
let[@zero_alloc] weighted_mean t ~side ~horizon = average t side horizon true
