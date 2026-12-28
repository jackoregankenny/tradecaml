open Slice
module F = Stdlib_upstream_compatible.Float_u

let maker slot =
  let open Pure in
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let size = if Blind.Past.time past = slot then 1 else 0 in
    #{ bid = 99; bid_size = size; ask = 101; ask_size = size })

let slots = 32

let record random ~half_spread =
  let open Hindsight in
  let book = create () in
  let recorder = Blind.Recorder.create book in
  let show time bid ask =
    touch book ~bid ~ask;
    Blind.Recorder.see recorder ~time ()
  in
  let place side price lots =
    rested book ~side ~price ~lots;
    resized book ~side ~price ~by:lots
  in
  let born = begin_event book in
  (* Leave a price on both sides even if all 32 orders go the same way. *)
  place Buy 98 (slots + 1);
  place Sell 102 (slots + 1);
  show 1 98 102;
  for slot = 1 to slots do
    ignore (begin_event book);
    let side, price = if Random.State.bool random then Buy, 98 else Sell, 102 in
    executed book ~side ~price ~born ~lots:1;
    resized book ~side ~price ~by:(-1);
    show (slot + 1) 98 102
  done;
  let mid = 95 + Random.State.int random 11 in
  let bid = mid - half_spread and ask = mid + half_spread in
  let at = length book - 1 in
  let bids = size book ~at ~side:Buy ~price:98 in
  let asks = size book ~at ~side:Sell ~price:102 in
  ignore (begin_event book);
  resized book ~side:Buy ~price:98 ~by:(-bids);
  resized book ~side:Sell ~price:102 ~by:(-asks);
  place Buy bid 1;
  place Sell ask 1;
  show (slots + 2) bid ask;
  recorder

let profit (result : Blind.Result.t) =
  assert (result.bought + result.sold = 1 && result.unclosed = 0);
  Blind.Result.worth result

let play day rule = Blind.run day ~delay:0 ~post_only:true rule

let choose days =
  let score slot =
    let rule = maker slot in
    Array.fold_left (fun sum day -> sum + profit (play day rule)) 0 days
  in
  let best = ref 1 and total = ref (score 1) in
  for slot = 2 to slots do
    let ticks = score slot in
    if ticks > !total then (best := slot; total := ticks)
  done;
  !best, !total

let test random rule trades =
  Float.Array.init 500 (fun _ ->
    let #(_, sealed) = Blind.split (record random ~half_spread:1) ~from:min_int in
    let result = Blind.test sealed ~delay:0 ~post_only:true rule in
    let outcome = float (profit result) in
    let side = if result.bought = 1 then 0 else 1 in
    Charts.add trades ~outcome [| side |];
    outcome)

let losses trades =
  let buys = Charts.bar trades ~chart:0 0 and sells = Charts.bar trades ~chart:0 1 in
  let buy_mean = F.to_float buys.#mean and sell_mean = F.to_float sells.#mean in
  let worst = if buy_mean < sell_mean then 0 else 1 in
  Charts.select trades ~chart:0 ~first:worst ~last:worst;
  let luck = Luck.create trades in
  Luck.run luck ~rows:(199 * Charts.length trades);
  Printf.printf "3. %d buys averaged %+.3f ticks. %d sells averaged %+.3f ticks.\n"
    buys.#rows buy_mean sells.#rows sell_mean;
  Printf.printf "   Luck found a result at least as unusual %.1f%% of the time.\n"
    (100. *. F.to_float (Luck.chance luck))

let live random rule monitor =
  let rec next () =
    if Still.length monitor = 200 then Printf.printf "No alarm in 200 days.\n"
    else begin
      let day = Blind.finish (record random ~half_spread:3) in
      Still.add monitor (float (profit (play day rule)));
      if F.to_float (Still.chance monitor) <= 0.05 then
        Printf.printf "First alarm on day %d.\n" (Still.length monitor)
      else next ()
    end
  in
  let wait = Still.wait monitor ~worse:2. in
  Printf.printf "4. Two ticks worse per day. ";
  if wait = max_int then Printf.printf "No estimate. "
  else Printf.printf "Estimated wait of %d days. " wait;
  next ()

let () =
  let seed = if Array.length Sys.argv = 1 then 1 else int_of_string Sys.argv.(1) in
  let random = Random.State.make [| seed |] in
  let days = Array.init 100 (fun _ -> Blind.finish (record random ~half_spread:1)) in
  let first = play days.(0) (maker 1) in
  Printf.printf "1. Seed %d, day 1, slot 1. %s at %d, closed at %d. %+d ticks.\n"
    seed (if first.bought = 1 then "Bought" else "Sold") (abs first.cash) (abs first.closing) (profit first);
  let slot, total = choose days in
  let rule = maker slot in
  let trades = Charts.create ~bins:[| 2 |] in
  let results = test random rule trades in
  let monitor = Still.create results in
  Printf.printf "2. Slot %d won out of %d. %+.3f ticks/day over %d days, %+.3f over the next %d.\n"
    slot slots (float total /. float (Array.length days)) (Array.length days)
    (F.to_float (Still.expected monitor)) (Float.Array.length results);
  losses trades;
  live random rule monitor
