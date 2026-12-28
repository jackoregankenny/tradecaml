open Profit
module F = Stdlib_upstream_compatible.Float_u

let () =
  (* One stock, counted in cents. The first 10 seconds count as "after". *)
  let ledger = Ledger.create ~after:10. ~worth:[| 1. |] in
  let curve = Curve.create ~parts:4 and parts = Array.make 4 0. in
  let price time cents =
    Ledger.price ledger ~time ~stock:0 cents;
    Ledger.read ledger parts;
    Curve.record curve ~time parts
  in
  price 0. 100.;
  (* Buy five lots for a cent less than the price, and pay two cents. *)
  Ledger.trade ledger ~time:1. ~stock:0 ~lots:5. ~price:99. ~fee:2.;
  price 4. 98.;
  price 60. 103.;
  let is part cents = assert (F.to_float (Ledger.part ledger part) = cents) in
  is Edge 5.;
  is After (-10.);
  is Holding 25.;
  is Fees (-2.);
  let #{ drop; peak; trough; back } : Curve.fall = Curve.worst_fall curve ~first:0 ~last:2 in
  assert (F.to_float drop = 7. && peak = 0 && trough = 1 && back = 2)
