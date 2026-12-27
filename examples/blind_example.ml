(* Two market makers against a tiny recorded market. Neither can see the
   future: the compiler turns down a strategy that tries. *)
open Pure

type seen = { bid : int; ask : int }

(* Join both sides of the market, holding at most [limit] either way. *)
let joiner ~limit =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let { bid; ask } = Blind.Past.seen past in
    #{ bid; bid_size = Int.min 1 (Blind.Past.can_buy past ~limit);
       ask; ask_size = Int.min 1 (Blind.Past.can_sell past ~limit) })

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

(* Two traders swap one lot at the bid, then at the ask, over and over. *)
let record events =
  let h = Hindsight.create () in
  let r = Blind.Recorder.create h in
  for i = 0 to events - 1 do
    let now = Hindsight.begin_event h in
    (match i mod 4 with
     | 1 -> Hindsight.executed h ~lots:1 ~side:Buy ~price:100 ~born:now
     | 3 -> Hindsight.executed h ~lots:1 ~side:Sell ~price:101 ~born:now
     | _ -> ());
    if i = 0 then begin
      Hindsight.resized h ~side:Buy ~price:100 ~by:1;
      Hindsight.resized h ~side:Sell ~price:101 ~by:1
    end;
    Hindsight.touch h ~bid:100 ~ask:101;
    Blind.Recorder.see r ~time:(10 * i) { bid = 100; ask = 101 }
  done;
  r

let () =
  let #(morning, afternoon) = Blind.split (record 1000) ~from:5000 in
  (* Study the morning as often as you like. *)
  let run ~delay s = Blind.run morning ~delay ~post_only:true s in
  let quick = run ~delay:0 (joiner ~limit:1) and slow = run ~delay:45 (joiner ~limit:1) in
  assert (Blind.Result.worth quick > Blind.Result.worth slow);
  assert (Blind.Result.worth (run ~delay:0 (patient ~calm:3)) > 0);
  (* The afternoon answers once. Asking again would not compile. *)
  let answer = Blind.test afternoon ~delay:0 ~post_only:true (joiner ~limit:1) in
  assert (Blind.Result.worth answer = Blind.Result.worth quick)
