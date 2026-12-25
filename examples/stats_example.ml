open Stats
open Colstore

(* A probe runs every 10 ms until a single 1000 ms stall. *)
let () =
  let raw = Latency.create ~bits:10 ~limit:10_000 in
  let corrected = Latency.create ~bits:10 ~limit:10_000 in
  let probe ms =
    Latency.record raw ms;
    Latency.record_corrected corrected ~interval:10 ms
  in
  for _ = 1 to 100 do probe 1 done;
  probe 1000;
  assert (Latency.quantile raw 0.99 = Value 1);
  assert (Latency.quantile corrected 0.99 = Value 980)

let () =
  let t = Ewm.create ~half_life:10. in
  Ewm.add_pair t ~at:#0. #3. #6.;
  Ewm.add_pair t ~at:#10. #6. #3.;
  assert (Float_u.to_float (Ewm.mean t) = 5.);
  assert (Float_u.to_float (Ewm.correlation t) < -0.99999)

let () =
  let prices = Column.create () and vol = Column.create () in
  Column.reserve prices 3;
  Column.reserve vol 3;
  Array.iteri (Column.set prices) [|100.; 110.; 100.|];
  Realised.close_to_close ~src:prices ~dst:vol ~first:0 ~p:2 ~periods_per_year:#252. ~from:0 ~n:3;
  assert (Float.is_nan (Column.get vol 1));
  assert (abs_float (Column.get vol 2 -. sqrt 504. *. log 1.1) < 1e-12)
