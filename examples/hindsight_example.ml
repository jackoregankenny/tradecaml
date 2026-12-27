open Tradecaml
open Hindsight

let () =
  let h = create () in
  let at = begin_event h in
  rested h ~side:Sell ~price:103 ~lots:20;
  resized h ~side:Sell ~price:103 ~by:20;
  touch h ~bid:min_int ~ask:103;
  let born = begin_event h in
  rested h ~side:Buy ~price:100 ~lots:12;
  resized h ~side:Buy ~price:100 ~by:12;
  touch h ~bid:100 ~ask:103;
  assert (fill h ~at ~side:Buy ~price:100 = never);
  let trade = begin_event h in
  executed h ~side:Buy ~price:100 ~born ~lots:5;
  resized h ~side:Buy ~price:100 ~by:(-5);
  touch h ~bid:100 ~ask:103;
  (* The buy at 100 traded partially. An earlier ghost was ahead of
     it, a later one behind. A better bid would have traded too. *)
  assert (fill h ~at ~side:Buy ~price:100 = trade);
  assert (fill_lots h ~at ~event:trade ~side:Buy ~price:100 = 5);
  assert (fill_after h ~at ~after:trade ~side:Buy ~price:100 = never);
  assert (size h ~at:born ~side:Buy ~price:100 = 12);
  assert (size h ~at:trade ~side:Buy ~price:100 = 7);
  assert (fill h ~at:born ~side:Buy ~price:100 = never);
  assert (fill h ~at:born ~side:Buy ~price:101 = trade);
  assert (fill h ~at ~side:Buy ~price:103 = marketable);
  let dst = Array.make 6 0 in
  raster h ~side:Buy ~ats:[| at; born; trade |] ~low:100 ~height:2 ~dst;
  assert (dst = [| trade; never; never; trade; trade; never |])
