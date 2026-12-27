(* At 64 events/s a maker refreshes its quote every few seconds. A
   replacement is two events, cancel then add. Ids are birth events,
   so even partial trades carry the right priority into Hindsight. *)
open Tradecaml

type t = {
  map : Ui.Fill_map.t;
  history : Hindsight.t;
  book : Lob.t;
  rng : Gen.rng;
  quotes : (int * Hindsight.side * int) array;
  mutable next : int;
  mutable fair : float;
  mutable drift : float;
  mutable burst : int;
  mutable quiet : bool;
}

let create ?(seed = 708l) () =
  let history = Hindsight.create () in
  { map = Ui.Fill_map.create ~horizon:10. history; history; book = Lob.create ~orders:256 ();
    rng = Gen.rng seed; quotes = Array.make 96 (-1, Hindsight.Buy, 0); next = 0;
    fair = 10000.5; drift = 0.; burst = 0; quiet = false }

let random t n = int_of_float (Gen.next t.rng *. float n)
let direction t = if random t 2 = 0 then -1 else 1

let news t id =
  if id mod 2048 = 0 then begin
    t.quiet <- random t 5 = 0;
    t.drift <- (Gen.next t.rng -. 0.5) *. 0.006
  end;
  if not t.quiet && id > 512 && t.burst = 0 && random t 2300 = 0 then
    t.burst <- direction t * (90 + random t 160);
  let impact = Int.compare t.burst 0 in
  t.burst <- t.burst - impact;
  let noise = Gen.next t.rng +. Gen.next t.rng -. 1. in
  t.fair <- t.fair +. (10000.5 -. t.fair) /. 25000.
            +. (if t.quiet then 0.018 *. noise else 0.18 *. noise +. t.drift +. 0.055 *. float impact);
  impact

let submit t id buy price qty tif =
  let side = if buy then Lob.Buy else Sell in
  ignore (Lob.limit t.book ~id ~side ~price ~qty ~tif);
  for j = 0 to Lob.trades t.book - 1 do
    let side = if buy then Hindsight.Sell else Buy in
    let price = Lob.trade_price t.book j and lots = Lob.trade_qty t.book j in
    Hindsight.executed t.history ~side ~price ~born:(Lob.trade_maker t.book j) ~lots;
    Hindsight.resized t.history ~side ~price ~by:(-lots)
  done;
  let lots = Lob.resting t.book id in
  if lots > 0 then begin
    let side = if buy then Hindsight.Buy else Sell in
    Hindsight.rested t.history ~side ~price ~lots;
    Hindsight.resized t.history ~side ~price ~by:lots
  end

let cancel t =
  let id, side, price = t.quotes.(t.next) in
  let lots = Lob.resting t.book id in
  if lots = 0 then false
  else begin
    ignore (Lob.cancel t.book ~id);
    Hindsight.resized t.history ~side ~price ~by:(-lots);
    true
  end

let step t =
  let id = Hindsight.begin_event t.history in
  let impact = news t id in
  Lob.clear_trades t.book;
  let bid = int_of_float (floor t.fair) in
  let flow = random t 100 in
  if id >= 96 && flow < (if impact <> 0 then 43 else if t.quiet then 6 else 19) then begin
    let informed = impact <> 0 && flow < 36 in
    let buy = if informed then impact > 0 else direction t > 0 in
    let price = if buy then bid + 2 else bid - 1 in
    submit t id buy price (1 + random t (if informed then 22 else 12)) Ioc
  end else if not (cancel t) then begin
    let buy = if id < 96 then id mod 2 = 0 else direction t > 0 in
    let away = if random t 4 = 0 then 0 else random t 10 in
    let price = if buy then bid - away else bid + 1 + away in
    submit t id buy price (3 + random t 14) Day;
    t.quotes.(t.next) <- (id, (if buy then Hindsight.Buy else Sell), price);
    t.next <- (t.next + 1) mod Array.length t.quotes
  end;
  let bid = Lob.best_bid t.book and ask = Lob.best_ask t.book in
  Hindsight.touch t.history ~bid ~ask;
  Ui.Fill_map.append t.map ~time:(34200. +. float id /. 64.) ~bid ~ask

let run t count = for _ = 1 to count do step t done
