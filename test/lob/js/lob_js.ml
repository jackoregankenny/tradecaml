(* The same extremes must work with js_of_ocaml's 32-bit arithmetic. *)
let invalid f = match f () with exception Invalid_argument _ -> true | _ -> false

let () =
  assert (max_int = 2_147_483_647);
  let b = Lob.create ~orders:16 () in
  let low = min_int + 1 and high = max_int - 1 in
  let sell id price qty = Lob.limit b ~id ~side:Sell ~price ~qty ~tif:Day in
  assert (sell min_int low 1 = 0);
  assert (sell 0 high max_int = 0);
  assert (Lob.limit b ~id:1 ~side:Buy ~price:min_int ~qty:1 ~tif:Ioc = 0);
  assert (Lob.limit b ~id:1 ~side:Buy ~price:min_int ~qty:1 ~tif:Fok = 0);
  assert (invalid (fun () -> sell 1 high 1));
  assert (invalid (fun () -> Lob.amend b ~id:min_int ~price:high ~qty:1));
  assert (invalid (fun () -> Lob.amend b ~id:min_int ~price:max_int ~qty:1));
  assert (Lob.best_ask b = low && Lob.depth b Sell high = max_int);
  assert (Lob.limit b ~id:max_int ~side:Buy ~price:max_int ~qty:max_int ~tif:Fok = max_int);
  assert (Lob.trade_maker b 0 = min_int && Lob.resting b 0 = 1);
  assert (Lob.cancel b ~id:0);
  for id = 1 to 512 do
    assert (Lob.limit b ~id ~side:Buy ~price:(low + (id * 65536)) ~qty:1 ~tif:Day = 0)
  done;
  for id = 1 to 256 do assert (Lob.cancel b ~id:(2 * id)) done;
  assert (Lob.limit b ~id:min_int ~side:Sell ~price:min_int ~qty:256 ~tif:Ioc = 256);
  assert (Lob.orders b = 0 && Lob.best_bid b = min_int && Lob.best_ask b = max_int);
  print_endline "lob in js: all checks passed"
