open Blind

let check times delay expected =
  let h = Hindsight.create () in
  let r = Recorder.create h in
  Array.iteri (fun i time ->
      ignore (Hindsight.begin_event h : int);
      if i > 0 then Hindsight.resized h ~side:Sell ~price:(9 + i) ~by:(-3);
      Hindsight.rested h ~side:Sell ~price:(10 + i) ~lots:3;
      Hindsight.resized h ~side:Sell ~price:(10 + i) ~by:3;
      Hindsight.touch h ~bid:min_int ~ask:(10 + i);
      Recorder.see r ~time i) times;
  let s =
    let open Pure in
    strategy ~start:(fun () -> ()) (fun () p ->
        let bid = if Past.seen p = 0 then 20 else Past.bid p in
        #{ bid; bid_size = 3; ask = no_ask; ask_size = 0 })
  in
  let log = Log.create () in
  let result = run ~log (finish r) ~delay ~post_only:false s in
  assert (result.sent = 1);
  match expected with
  | None -> assert (result.taken = 0 && Log.length log = 0)
  | Some e ->
      assert (result.taken = 3 && result.cash = -3 * (10 + e));
      assert (Log.length log = 1 && Log.event log 0 = e && Log.price log 0 = 10 + e && Log.lots log 0 = 3)

let buy price lots sizes =
  let h = Hindsight.create () in
  let r = Recorder.create h in
  Array.iteri (fun time by ->
      ignore (Hindsight.begin_event h : int);
      if by > 0 then Hindsight.rested h ~side:Sell ~price ~lots:by;
      Hindsight.resized h ~side:Sell ~price ~by;
      Hindsight.touch h ~bid:min_int ~ask:(if by < 0 then max_int else price);
      Recorder.see r ~time ()) sizes;
  let buyer =
    strategy ~start:(fun () -> ()) (fun () _ ->
        #{ bid = price; bid_size = lots; ask = no_ask; ask_size = 0 })
  in
  run (finish r) ~delay:0 ~post_only:false buyer

let invalid f =
  match f () with exception Invalid_argument _ -> () | _ -> failwith "expected overflow"

let () =
  assert (max_int = 2_147_483_647);
  let times = [| max_int - 3; max_int - 1; max_int - 1; max_int |] in
  check times 1 (Some 0);
  check times 2 (Some 2);
  check times 3 (Some 3);
  (* Past max_int, so after the last event. *)
  check times 4 None;
  check times max_int None;
  check [| min_int; -1; 0; max_int |] max_int (Some 1);
  (* An overflowing product, then two products that fit separately. *)
  invalid (fun () -> buy 50_000 50_000 [| 50_000 |]);
  invalid (fun () -> buy 50_000 25_000 [| 25_000; 25_000 |]);
  invalid (fun () -> buy (-50_000) 50_000 [| 50_000 |]);
  (* No money changes hands at zero. Only the lot count can overflow.
     Remove the first offer before replenishing so displayed depth fits. *)
  let r = buy 0 max_int [| max_int |] in
  assert (r.bought = max_int && r.taken = max_int && r.cash = 0);
  invalid (fun () -> buy 0 max_int [| max_int; -max_int; 1 |]);
  invalid (fun () -> Result.worth { r with cash = max_int; closing = 1 });
  invalid (fun () -> Result.worth { r with cash = min_int; closing = -1 });
  print_endline "blind in js: all checks passed"
