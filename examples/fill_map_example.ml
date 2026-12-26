open Ui

let () =
  let h = Hindsight.create () in
  let m = Fill_map.create ~horizon:10. h in
  let close time bid ask =
    Hindsight.touch h ~bid ~ask;
    Fill_map.append m ~time ~bid ~ask
  in
  ignore (Hindsight.begin_event h);
  close 0. 100 101;
  ignore (Hindsight.begin_event h);
  Hindsight.rested h ~side:Sell ~price:100;
  close 4. 99 100;
  let dst = [| 0 |] in
  let draw () =
    Fill_map.raster m ~mode:Outcome ~start:0. ~stop:2. ~low:100 ~columns:1 ~rows:1 ~dst
  in
  draw ();
  assert (dst.(0) = Fill_map.pending);
  ignore (Hindsight.begin_event h);
  close 14. 101 102;
  draw ();
  assert (dst.(0) = 3);
  let buys = [| Fill_map.stats () |] in
  Fill_map.by_distance m ~start:0. ~stop:4. ~patience:2. ~side:Buy ~dst:buys;
  assert (Fill_map.share buys.(0) = 0.5);
  assert (Fill_map.mean_wait buys.(0) = 1.);
  assert (Fill_map.mean_markout buys.(0) = 1.5)
