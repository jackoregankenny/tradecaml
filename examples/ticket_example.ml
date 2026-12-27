open Md
open Working

let contract = Instrument.make ~symbol:"TEST" ~tick:0.25 ()
let limit = 10

type order = Place of side | Change of int

let room w = function
  | Buy -> limit - position w - could_buy w
  | Sell -> limit + position w - could_sell w

let check w ~last order ~price ~lots =
  match Instrument.to_ticks contract price with
  | exception Invalid_argument _ -> Error "Invalid price"
  | p when Instrument.of_ticks contract p <> price -> Error "Not a whole tick"
  | _ when lots <= 0 || lots > 8 -> Error "Choose 1 to 8 lots"
  | p when abs (p - last) > 4 -> Error "More than four ticks from the market"
  | p ->
      let fit n = if lots > n then Error "Position could exceed 10 lots" else Ok p in
      match order with
      | Place side -> fit (room w side)
      | Change id when not (live w id) -> Error "Order finished"
      (* Only credit the lots the exchange has confirmed on this order. *)
      | Change id -> fit (room w (side id) + left w id)

let send w ~last order ~price ~lots =
  let ( let* ) = Result.bind in
  let* price = check w ~last order ~price ~lots in
  match order with
  | Place side -> Ok (place w side ~price ~lots)
  | Change id -> change w id ~price ~lots; Ok id

let cancel_all w = update w ~limit

let status w ~last =
  let working side =
    let lots = ref 0 in
    iter w (fun id -> if Working.side id = side then lots := !lots + left w id);
    !lots
  in
  Printf.sprintf "Position %d | working %d bid, %d offered | could buy %d, sell %d | profit %d ticks"
    (position w) (working Buy) (working Sell) (could_buy w) (could_sell w)
    (cash w + position w * last)

let () =
  let w = create () and last = Instrument.to_ticks contract 100.25 in
  let bid = check w ~last (Place Buy) in
  assert (bid ~price:100.10 ~lots:1 = Error "Not a whole tick");
  assert (bid ~price:100.00 ~lots:9 = Error "Choose 1 to 8 lots");
  assert (bid ~price:98.75 ~lots:1 = Error "More than four ticks from the market");
  assert (unsent w = 0);
  let send order price lots = Result.get_ok (send w ~last order ~price ~lots) in
  let answer order action price total =
    let #{ id; action = a; price = p; total = n; _ } = take w in
    assert (id = order && a = action && p = price && n = total);
    accepted w id ~price ~left:total
  in
  let buy = send (Place Buy) 100.00 5 in
  answer buy New 400 5;
  let changed = send (Change buy) 99.75 6 in
  assert (changed = buy);
  answer buy Move 399 6;
  let sell = send (Place Sell) 100.50 4 in
  answer sell New 402 4;
  cancel_all w;
  assert (unsent w = 2 && wanted w Buy = 0 && wanted w Sell = 0);
  let #{ id; action; _ } = take w in
  assert (id = buy && action = Cancel);
  filled w buy ~price:399 ~lots:3;
  assert (status w ~last =
    "Position 3 | working 3 bid, 4 offered | could buy 3, sell 4 | profit 6 ticks");
  (* Three bought and five more would fit, but the other three could trade too. *)
  assert (bid ~price:100.00 ~lots:5 = Error "Position could exceed 10 lots");
  accepted w buy ~price:399 ~left:0;
  assert (bid ~price:100.00 ~lots:5 = Ok 400);
  answer sell Cancel 402 0;
  assert (count w = 0 && position w = 3)
