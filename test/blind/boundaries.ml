open Blind

let invalid f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "expected Invalid_argument"

let touch h =
  Hindsight.resized h ~side:Buy ~price:1 ~by:1;
  Hindsight.resized h ~side:Sell ~price:2 ~by:1;
  Hindsight.touch h ~bid:1 ~ask:2

let missing_size () =
  List.iter (fun side ->
      let h = Hindsight.create () in
      let r = Recorder.create h in
      ignore (Hindsight.begin_event h : int);
      Hindsight.resized h ~side ~price:(if side = Buy then 1 else 2) ~by:1;
      Hindsight.touch h ~bid:1 ~ask:2;
      invalid (fun () -> Recorder.see r ~time:0 ())) [Buy; Sell]

let close h =
  ignore (Hindsight.begin_event h : int);
  touch h

let split_at_zero r =
  let #(_, _) = split r ~from:0 in
  ()

let recorder split_day =
  let h = Hindsight.create () in
  let r = Recorder.create h in
  let see time = Recorder.see r ~time time in
  invalid (fun () -> see 0);
  ignore (Hindsight.begin_event h : int);
  invalid (fun () -> see 1);
  invalid (fun () -> finish r);
  touch h;
  invalid (fun () -> Recorder.create h);
  invalid (fun () -> finish r);
  invalid (fun () -> split_at_zero r);
  see 1;
  invalid (fun () -> see 1);
  close h;
  invalid (fun () -> see 0);
  see 2;
  let day =
    if split_day then (let #(d, _) = split r ~from:3 in d) else finish r
  in
  invalid (fun () -> see 3);
  invalid (fun () -> finish r);
  invalid (fun () -> split_at_zero r);
  invalid (fun () -> Hindsight.begin_event h);
  assert (Day.length day = 2 && Hindsight.length h = 2);
  day

let skipped () =
  let h = Hindsight.create () in
  let r = Recorder.create h in
  close h; close h;
  invalid (fun () -> Recorder.see r ~time:0 ());
  invalid (fun () -> Recorder.see r ~time:0 ());
  assert (Hindsight.length h = 2)

let contents log =
  List.init (Log.length log) (fun i ->
      Log.event log i, Log.side log i, Log.price log i, Log.lots log i, Log.taken log i)

let bounds log =
  let before = contents log in
  List.iter (fun i ->
      invalid (fun () -> Log.event log i);
      invalid (fun () -> Log.side log i);
      invalid (fun () -> Log.price log i);
      invalid (fun () -> Log.lots log i);
      invalid (fun () -> Log.taken log i);
      assert (contents log = before)) [min_int; -1; Log.length log; max_int]

let one bid ask : quote = #{ bid; bid_size = 1; ask; ask_size = 1 }

let orders (bad : int) =
  let open Pure in
  strategy ~start:(fun () -> ()) (fun () p ->
      let open Past in
      if seen p <> event p + 1 || time p <> seen p then failwith "recorder changed";
      if event p = 0 then (if bad = 0 then one 2 no_ask else one no_bid 1)
      else
        match bad with
        | 1 -> one 1 1
        | 2 -> one 3 1
        | 3 -> one (ago p (-1)) no_ask
        | 4 -> one (ago p 2) no_ask
        | 5 -> one (as_of p ~time:3) no_ask
        | _ -> one no_bid 1)

let check () =
  skipped ();
  missing_size ();
  let day = recorder false and other = recorder true in
  let log = Log.create () in
  bounds log;
  let good = orders 0 in
  let run day delay s = run day ~log ~delay ~post_only:false s in
  let result = run day 0 good in
  let trades = contents log in
  assert (trades = [0, Hindsight.Buy, 2, 1, true; 1, Hindsight.Sell, 1, 1, true]);
  bounds log;
  invalid (fun () -> Result.worth { result with cash = max_int; closing = 1 });
  invalid (fun () -> Result.worth { result with cash = min_int; closing = -1 });
  (* A run refused outright leaves the log. One that fails leaves its trades. *)
  let reject delay ~leaves s =
    invalid (fun () -> run day delay s);
    assert (contents log = leaves);
    invalid (fun () ->
        let h = Hindsight.create () in
        let r = Recorder.create h in
        for time = 1 to 2 do
          close h;
          Recorder.see r ~time time
        done;
        let #(_, sealed) = split r ~from:min_int in
        test ~log sealed ~delay ~post_only:false s);
    assert (contents log = leaves);
    assert (run day 0 good = result && contents log = trades)
  in
  reject (-1) good ~leaves:trades;
  List.iter (fun bad -> reject 0 (orders bad) ~leaves:[0, Hindsight.Sell, 1, 1, true]) [1; 2; 3; 4; 5];
  assert (run other 0 good = result && contents log = trades)
