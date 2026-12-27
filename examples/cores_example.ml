(* A bid behind the queue. Every fourth event trades at the bid. *)
let record () =
  let h = Hindsight.create () in
  let r = Blind.Recorder.create h in
  for time = 0 to 99 do
    let born = Hindsight.begin_event h in
    if time mod 4 = 3 then Hindsight.executed h ~lots:1 ~side:Buy ~price:100 ~born;
    if time = 0 then begin
      Hindsight.resized h ~side:Buy ~price:100 ~by:1;
      Hindsight.resized h ~side:Sell ~price:101 ~by:1
    end;
    Hindsight.touch h ~bid:100 ~ask:101;
    Blind.Recorder.see r ~time 100
  done;
  Blind.finish r

let join limit =
  let open Pure in
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    #{ bid = Blind.Past.seen past; bid_size = Int.min 1 (Blind.Past.can_buy past ~limit);
       ask = Blind.no_ask; ask_size = 0 })

let () =
  let day = record () in
  let strategies = [|join 3; join 1; join 5|] in
  let buy s = Blind.run day ~delay:0 ~post_only:true s in
  let results = Cores.map ~cores:2 buy strategies in
  assert (Array.map Blind.Result.position results = [|3; 1; 5|])
