open Tradecaml
module Axis = Slice.Axis
module Charts = Slice.Charts

(* Twelve six-hour sessions. A big buyer or seller works an order over
   several seconds. Other makers pull back on the side getting hit, and
   the price tends to keep moving as the order goes through. The clock
   never enters the price or order process. *)
let seconds = 6 * 3600
let days = 12
let horizon = 10
let limit = 10

let names n f = Axis.names (Array.init n f)
let axes = [|
  "time", "Time of day", names 12 (fun i -> Text.pad2 (9 + i / 2) ^ (if i mod 2 = 0 then ":00" else ":30"));
  "spread", "Gap between prices · ticks", names 4 (fun i -> string_of_int (i + 1));
  "queue", "Queue on our side · % of both",
    names 10 (fun i -> string_of_int (10 * i) ^ "–" ^ string_of_int (10 * (i + 1)) ^ "%");
  "move", "Price move in last 5 seconds · ticks", Axis.cuts [| -5.; -3.; -2.; -1.; 0.; 1.; 2.; 3.; 5. |];
  "wait", "Order wait · seconds", names 7 (fun i -> if i = 6 then "6+" else string_of_int i);
  "held", "Lots held before trade", names (2 * limit + 1) (fun i -> string_of_int (i - limit))
|]

let create () = Charts.create ~bins:(Array.map (fun (_, _, axis) -> Axis.bins axis) axes)

type quote = { bid : int; ask : int; mid : float; bids : int; asks : int; side : int }

let session rng =
  let random n = int_of_float (Gen.next rng *. float n) in
  let sign () = if random 2 = 0 then -1 else 1 in
  let price = ref 10000 and flow = ref 0 in
  Array.init (seconds + horizon) (fun _ ->
      if !flow = 0 then (if random 16 = 0 then flow := sign ())
      else if random 5 = 0 then flow := 0;
      let r = random 100 in
      let gap = if r < 75 then 1 else if r < 92 then 2 else if r < 98 then 3 else 4 in
      let bid = !price - (gap + random 2) / 2 in
      let ask = bid + gap in
      let depth side = if !flow = -side then 1 + random 4 else 6 + random 11 in
      let bids = depth 1 in
      let asks = depth (-1) in
      (* One visitor every four seconds on average. A buy by the
         visitor means our resting sell trades, so our side is -1. *)
      let side = if random 4 <> 0 then 0 else if !flow <> 0 && random 10 < 9 then - !flow else sign () in
      price := !price + (if random 10 < 7 then !flow else sign ());
      { bid; ask; mid = float (bid + ask) *. 0.5; bids; asks; side })

(* Quote one lot on each side up to the position limit. Renew on a price
   change or a fill. A trade earns half the gap plus the signed change
   in the middle price over the next ten seconds. *)
let add_day rng charts =
  let quotes = session rng in
  let buy = ref 0 and sell = ref 0 and position = ref 0 in
  let _, _, move = axes.(3) in
  for i = 0 to seconds - 1 do
    let q = quotes.(i) and prev = quotes.(Int.max 0 (i - 1)) in
    if q.bid <> prev.bid then buy := i;
    if q.ask <> prev.ask then sell := i;
    if q.side <> 0 && q.side * !position < limit then begin
      let born, price, depth = if q.side > 0 then buy, q.bid, q.bids else sell, q.ask, q.asks in
      let outcome = float q.side *. (quotes.(i + horizon).mid -. float price) in
      let change = q.mid -. quotes.(Int.max 0 (i - 5)).mid in
      Charts.add charts ~outcome
        [| i / 1800; q.ask - q.bid - 1; 10 * depth / (q.bids + q.asks); Axis.bin move change;
           Int.min 6 (i - !born); !position + limit |];
      (* The opposite quote can return only after this fill frees capacity. *)
      if !position = limit then buy := i + 1;
      if !position = -limit then sell := i + 1;
      position := !position + q.side;
      born := i + 1
    end
  done

let generate () =
  let rng = Gen.rng 708l in
  fun charts -> add_day rng charts

(* A circular shift preserves both the overall average and runs of losses. *)
let scramble src dst ~first ~stop =
  let n = Charts.length src and bars = Array.make (Array.length axes) 0 in
  for i = first to stop - 1 do
    for chart = 0 to Array.length bars - 1 do
      bars.(chart) <- Charts.place src ~chart i
    done;
    Charts.add dst ~outcome:(Charts.outcome src ((i + n / 3) mod n)) bars
  done
