(* Check the reserved ticks, complemented sell prices and grid arithmetic
   with js_of_ocaml's 32-bit ints. *)
open Hindsight

let () =
  assert (max_int = 2_147_483_647);
  let h = create () and low = min_int + 1 and high = max_int - 1 in
  let at = begin_event h in
  touch h ~bid:min_int ~ask:max_int;
  let born = begin_event h in
  rested h ~side:Sell ~price:low ~lots:max_int;
  resized h ~side:Sell ~price:low ~by:max_int;
  (match resized h ~side:Sell ~price:low ~by:1 with
   | exception Invalid_argument _ -> ()
   | () -> assert false);
  touch h ~bid:min_int ~ask:low;
  let trade = begin_event h in
  executed h ~side:Sell ~price:low ~born ~lots:max_int;
  resized h ~side:Sell ~price:low ~by:(-max_int);
  rested h ~side:Buy ~price:high ~lots:3;
  resized h ~side:Buy ~price:high ~by:3;
  touch h ~bid:high ~ask:max_int;
  assert (size h ~at:born ~side:Sell ~price:low = max_int);
  assert (size h ~at:trade ~side:Sell ~price:low = 0);
  assert (next h ~at:trade ~side:Buy ~price:high = min_int);
  assert (next h ~at:born ~side:Sell ~price:low = max_int);
  assert (fill_after h ~at ~after:born ~side:Sell ~price:low = trade);
  assert (fill_lots h ~at ~event:trade ~side:Sell ~price:low = max_int);
  assert (fill_lots h ~at:born ~event:trade ~side:Sell ~price:low = 3);
  assert (fill h ~at ~side:Buy ~price:low = born);
  assert (fill h ~at:born ~side:Sell ~price:high = trade);
  assert (fill h ~at:trade ~side:Sell ~price:high = marketable);
  let dst = Array.make 3 0 and ats = [| at; born; trade |] in
  raster h ~side:Sell ~ats ~low ~height:1 ~dst;
  assert (dst.(0) = trade && dst.(1) = trade && dst.(2) = marketable);
  (match raster h ~side:Sell ~ats ~low ~height:max_int ~dst with
   | exception Invalid_argument _ -> ()
   | () -> assert false);
  assert (dst.(0) = trade);
  print_endline "hindsight in js: all checks passed"
