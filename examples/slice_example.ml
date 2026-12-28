open Slice
module F = Stdlib_upstream_compatible.Float_u

let () =
  let spread = Axis.cuts [| 2. |] in
  let side = Axis.names [| "Buy"; "Sell" |] in
  let t = Charts.create ~bins:[| Axis.bins spread; Axis.bins side |] in
  let trade ticks side profit =
    Charts.add t ~outcome:profit [| Axis.bin spread ticks; side |]
  in
  trade 1. 0 4.;
  trade 2. 0 (-6.);
  trade 3. 1 2.;
  (* Spreads of two ticks or more. *)
  Charts.select t ~chart:0 ~first:1 ~last:1;
  let #{ rows; total; _ } : Charts.group = Charts.kept t in
  assert (rows = 2 && F.to_float total = -4.);
  let #{ rows; total; _ } : Charts.group = Charts.bar t ~chart:1 0 in
  assert (rows = 1 && F.to_float total = -6.)
