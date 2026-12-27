open Blind

let check times delay expected =
  let h = Hindsight.create () in
  let r = Recorder.create h in
  Array.iteri (fun i time ->
      ignore (Hindsight.begin_event h : int);
      if i > 0 then Hindsight.resized h ~side:Sell ~price:(9 + i) ~by:(-1);
      Hindsight.resized h ~side:Sell ~price:(10 + i) ~by:1;
      Hindsight.touch h ~bid:min_int ~ask:(10 + i);
      Recorder.see r ~time i) times;
  let s =
    let open Pure in
    strategy ~start:(fun () -> ()) (fun () p ->
        if Past.seen p = 0 then #(20, no_ask) else #(Past.bid p, no_ask))
  in
  let log = Log.create () in
  let result = run ~log (finish r) ~delay ~post_only:false s in
  assert (result.sent = 1);
  match expected with
  | None -> assert (result.taken = 0 && Log.length log = 0)
  | Some e ->
      assert (result.taken = 1 && result.cash = -(10 + e));
      assert (Log.length log = 1 && Log.event log 0 = e && Log.price log 0 = 10 + e)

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
  (* 50,000 bought at 50,000 comes to more than a 32-bit int holds. *)
  let h = Hindsight.create () in
  let r = Recorder.create h in
  for time = 1 to 50_000 do
    ignore (Hindsight.begin_event h : int);
    if time = 1 then begin
      Hindsight.resized h ~side:Buy ~price:1 ~by:1;
      Hindsight.resized h ~side:Sell ~price:50_000 ~by:50_000
    end;
    Hindsight.touch h ~bid:1 ~ask:50_000;
    Recorder.see r ~time ()
  done;
  let buyer =
    let open Pure in
    strategy ~start:(fun () -> ()) (fun () p ->
        if Past.cash p > 0 then failwith "a wrong sign";
        #(50_000, no_ask))
  in
  let too_much f = match f () with exception Invalid_argument _ -> true | _ -> false in
  assert (too_much (fun () -> run (finish r) ~delay:0 ~post_only:false buyer));
  let r : Result.t = { bought = 50_000; sold = 0; taken = 0; refused = 0; sent = 0; cash = 0; mark = 50_000 } in
  assert (too_much (fun () -> Result.worth r));
  print_endline "blind in js: all checks passed"
