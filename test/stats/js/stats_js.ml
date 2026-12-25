open Colstore
open Stats

let () =
  assert (Sys.int_size = 32);
  let h = Latency.create ~bits:8 ~limit:max_int in
  for i = 0 to 30 do
    let x = 1 lsl i in
    Latency.record h (x - 1);
    Latency.record h x;
    match Latency.quantile h 1. with Value v -> assert (v = x) | _ -> assert false
  done;
  Latency.record h max_int;
  Latency.iter h ~f:(fun ~lo ~hi ~count ->
    assert (lo >= 0 && hi >= lo && count > 0);
    if hi = max_int then assert (lo = 511 lsl 22));
  (* Fill a histogram in 31 merges, then verify atomic rejection. *)
  let one = Latency.create ~bits:1 ~limit:0 and full = Latency.create ~bits:1 ~limit:0 in
  Latency.record one max_int;
  for _ = 1 to 31 do Latency.merge ~dst:full full; Latency.merge ~dst:full one done;
  (try Latency.record full 0; assert false with Invalid_argument _ -> ());
  assert (Latency.count full = max_int && Latency.overflow full = max_int);
  (match Latency.quantile full 1. with Overflow -> () | _ -> assert false);
  assert (Float_u.to_float (Latency.mean full) = float_of_int max_int);
  let t = Ewm.create ~half_life:1. in
  Ewm.add_pair t ~at:#0. #1. #4.;
  Ewm.add_pair t ~at:#1. #4. #1.;
  assert (Float_u.to_float (Ewm.mean t) = 3.);
  assert (Float_u.to_float (Ewm.correlation t) < -0.99999);
  let src = Column.create () and dst = Column.create () in
  Column.reserve src 4; Column.reserve dst 4;
  for i = 0 to 3 do Column.set src i (if i = 1 then 11. else 10.) done;
  let run first p =
    Realised.yang_zhang ~open_:src ~close:src ~high:src ~low:src ~dst ~first ~p ~from:0 ~n:4 ~periods_per_year:#252.
  in
  run 0 2;
  assert (Float.is_nan (Column.get dst 1) && Column.get dst 2 > 0.);
  run 2 max_int;
  assert (Float.is_nan (Column.get dst 3));
  run max_int 1;
  assert (Float.is_nan (Column.get dst 3));
  print_endline "stats in js: all checks passed"
