open Ui

let () =
  let h = Hindsight.create () in
  let m = Fill_map.create ~horizon:10. h in
  let close time bid ask =
    Hindsight.touch h ~bid ~ask;
    Fill_map.append m ~time ~bid ~ask
  in
  let rest side price =
    Hindsight.rested h ~side ~price ~lots:1;
    Hindsight.resized h ~side ~price ~by:1
  in
  let trade side price born =
    Hindsight.executed h ~side ~price ~born ~lots:1;
    Hindsight.resized h ~side ~price ~by:(-1)
  in
  let bid = Hindsight.begin_event h in
  rest Buy 99;
  rest Buy 100;
  rest Sell 101;
  rest Sell 102;
  close 0. 100 101;
  let ask = Hindsight.begin_event h in
  trade Buy 100 bid;
  rest Sell 100;
  close 4. 99 100;
  let dst = [| 0 |] in
  let draw () =
    Fill_map.raster m ~mode:Outcome ~start:0. ~stop:2. ~low:100 ~columns:1 ~rows:1 ~dst
  in
  draw ();
  assert (dst.(0) = Fill_map.pending);
  ignore (Hindsight.begin_event h);
  trade Sell 100 ask;
  trade Sell 101 bid;
  rest Buy 101;
  close 14. 101 102;
  draw ();
  assert (dst.(0) = 3);
  let buys = [| Fill_map.stats () |] in
  Fill_map.by_distance m ~start:0. ~stop:4. ~patience:2. ~side:Buy ~dst:buys;
  assert (Fill_map.share buys.(0) = 0.5);
  assert (Fill_map.mean_wait buys.(0) = 1.);
  assert (Fill_map.mean_markout buys.(0) = 1.5)
