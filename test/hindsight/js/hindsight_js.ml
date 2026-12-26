(* Check the reserved ticks, complemented sell prices and grid arithmetic
   with js_of_ocaml's 32-bit ints. *)
open Hindsight

let () =
  assert (max_int = 2_147_483_647);
  let h = create () and low = min_int + 1 and high = max_int - 1 in
  let at = begin_event h in
  touch h ~bid:min_int ~ask:max_int;
  let born = begin_event h in
  rested h ~side:Sell ~price:low;
  touch h ~bid:min_int ~ask:low;
  let trade = begin_event h in
  executed h ~side:Sell ~price:low ~born;
  rested h ~side:Buy ~price:high;
  touch h ~bid:high ~ask:max_int;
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
