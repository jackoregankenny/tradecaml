open Blind

let check times delay expected =
  let h = Hindsight.create () in
  let r = Recorder.create h in
  Array.iteri (fun i time ->
      ignore (Hindsight.begin_event h : int);
      Hindsight.touch h ~bid:min_int ~ask:(10 + i);
      Recorder.see r ~time i) times;
  let s =
    let open Pure in
    strategy ~start:(fun () -> ()) (fun () p ->
        if Past.seen p = 0 then #(20, no_ask) else #(Past.bid p, no_ask))
  in
  let log = Log.create () in
  let result = run ~log (finish r) ~delay ~post_only:false s in
  assert (result.sent = 1 && result.taken = 1 && result.cash = -(10 + expected));
  assert (Log.length log = 1 && Log.event log 0 = expected && Log.price log 0 = 10 + expected)

let () =
  assert (max_int = 2_147_483_647);
  let times = [| max_int - 3; max_int - 1; max_int - 1; max_int |] in
  check times 1 0;
  check times 2 2;
  check times 3 3;
  check times 4 3;
  check times max_int 3;
  check [| min_int; -1; 0; max_int |] max_int 1;
  print_endline "blind in js: all checks passed"
