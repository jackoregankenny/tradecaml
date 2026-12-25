(* A resting order, and one that trades against it. *)
open Tradecaml

let () =
  let book = Lob.create () in
  let _ : int = Lob.limit book ~id:1 ~side:Sell ~price:10_050 ~qty:300 ~tif:Day in
  let filled = Lob.limit book ~id:2 ~side:Buy ~price:10_060 ~qty:100 ~tif:Ioc in
  (* The trade prints at the resting order's price, not the taker's limit. *)
  assert (filled = 100);
  assert (Lob.trades book = 1 && Lob.trade_price book 0 = 10_050);
  assert (Lob.resting book 1 = 200)
