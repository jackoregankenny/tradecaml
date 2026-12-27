(* Three market makers against tiny recorded markets. None can see the
   future: the compiler turns down a strategy that tries. *)
open Pure

type seen = { bid : int; ask : int }

(* Join both sides with [size] lots, never holding more than [limit] either way. *)
let joiner ~size ~limit =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let { bid; ask } = Blind.Past.seen past in
    #{ bid; bid_size = Int.min size (Blind.Past.can_buy past ~limit);
       ask; ask_size = Int.min size (Blind.Past.can_sell past ~limit) })

(* The same, but only once the market has stood still for [calm] events. *)
let patient ~calm =
  Blind.strategy ~start:(fun () -> ref 0) (fun still past ->
    let { bid; ask } = Blind.Past.seen past in
    let moved =
      Blind.Past.event past = 0 ||
      let prev = Blind.Past.ago past 1 in
      prev.bid <> bid || prev.ask <> ask
    in
    if moved then still := 0 else incr still;
    let size = if !still >= calm then 1 else 0 in
    #{ bid; bid_size = size; ask; ask_size = size })

(* [lots] at each of the best [levels] prices, so that some are already in the
   queue wherever the market goes next. *)
let layers ~levels ~lots ~limit =
  Blind.ladder ~start:(fun () -> ()) (fun () past quotes ->
    let { bid; ask } = Blind.Past.seen past in
    Blind.Quotes.limit quotes limit;
    if bid > Blind.no_bid && ask < Blind.no_ask then
      for i = 0 to levels - 1 do
        Blind.Quotes.bid quotes ~price:(bid - i) ~lots;
        Blind.Quotes.ask quotes ~price:(ask + i) ~lots
      done)

(* Two traders swap five lots at the bid, then at the ask, over and over. *)
let record events =
  let h = Hindsight.create () in
  let r = Blind.Recorder.create h in
  for i = 0 to events - 1 do
    let now = Hindsight.begin_event h in
    (match i mod 4 with
     | 1 -> Hindsight.executed h ~lots:5 ~side:Buy ~price:100 ~born:now
     | 3 -> Hindsight.executed h ~lots:5 ~side:Sell ~price:101 ~born:now
     | _ -> ());
    if i = 0 then begin
      Hindsight.resized h ~side:Buy ~price:100 ~by:5;
      Hindsight.resized h ~side:Sell ~price:101 ~by:5
    end;
    Hindsight.touch h ~bid:100 ~ask:101;
    Blind.Recorder.see r ~time:(10 * i) { bid = 100; ask = 101 }
  done;
  r

(* 0.3 ticks a lot to take, 0.2 back for resting. *)
let profit = Blind.(Result.profit ~make:(Fee.per_lot (-0.2)) ~take:(Fee.per_lot 0.3))

let () =
  let #(morning, afternoon) = Blind.split (record 1000) ~from:5000 in
  (* Study the morning as often as you like. *)
  let run ~delay s = Blind.run morning ~delay ~post_only:true s in
  let join = joiner ~size:3 ~limit:6 in
  let quick = run ~delay:0 join and slow = run ~delay:45 join in
  assert Float.(profit quick > profit slow);
  assert Float.(profit (run ~delay:0 (patient ~calm:3)) > 0.);
  (* The afternoon answers once. Asking again would not compile. *)
  let answer = Blind.test afternoon ~delay:0 ~post_only:true join in
  assert Float.(profit answer = profit quick);
  (* Now the same strategy on a new feed. Our bid trades in full. *)
  let orders = Working.create () in
  let live = Blind.Live.start join orders ~limit:4 in
  Blind.Live.see live ~time:0 { bid = 100; ask = 101 };
  let #{ Working.id; price; total; _ } = Working.take orders in
  Working.accepted orders id ~price ~left:total;
  let #{ Working.id = ask; _ } = Working.take orders in
  Working.accepted orders ask ~price:101 ~left:3;
  Working.filled orders id ~price ~lots:3;
  Blind.Live.see live ~time:1 { bid = 100; ask = 101 };
  let #{ Working.side; total; _ } = Working.take orders in
  assert (side = Buy && total = 1)

(* The bid falls a tick. Somebody joined the lower price before it did, and five
   lots then trade there. *)
let fall =
  let h = Hindsight.create () in
  let r = Blind.Recorder.create h in
  let event ~bid report =
    let now = Hindsight.begin_event h in
    report now;
    Hindsight.touch h ~bid ~ask:101;
    Blind.Recorder.see r ~time:now { bid; ask = 101 }
  in
  let show side price lots = Hindsight.resized h ~side ~price ~by:lots in
  event ~bid:100 (fun _ -> show Buy 100 5; show Buy 99 1; show Sell 101 5);
  event ~bid:100 (fun _ -> Hindsight.rested h ~side:Buy ~price:99 ~lots:5; show Buy 99 5);
  event ~bid:99 (fun _ -> show Buy 100 (-5));
  event ~bid:99 (fun now ->
    Hindsight.executed h ~side:Buy ~price:99 ~born:(now - 2) ~lots:5;
    show Buy 99 (-5));
  Blind.finish r

let () =
  let bought levels = (Blind.run fall ~delay:0 ~post_only:true (layers ~levels ~lots:2 ~limit:10)).bought in
  assert (bought 1 = 0);  (* It joined behind those five. *)
  assert (bought 2 = 2)   (* It had been waiting ahead of them. *)
