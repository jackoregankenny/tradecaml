(* A pair of buys and a sell, marked against a changing mid. *)
open Colstore
open Md
open Micro

let () =
  let trades = Trades.create () in
  Trades.append trades ~time:0. ~price:100. ~size:3. ~side:Buy;
  Trades.append trades ~time:1. ~price:102. ~size:1. ~side:Buy;
  Trades.append trades ~time:1. ~price:103. ~size:2. ~side:Sell;

  let quotes = Series.create () in
  List.iter (fun (time, mid) -> Series.append quotes time mid)
    [0., 100.; 1., 101.; 2., 102.; 10., 104.; 11., 105.];
  let times = Series.unsafe_xs quotes and mids = Series.unsafe_ys quotes in
  let n = Series.length quotes in
  let cursor = Asof.create () in
  let i = Asof.find cursor times ~n (Float_u.of_float 1.5) in
  assert (i = 1 && Column.get mids i = 101.);

  let s = Sampler.create ~width:2. () in
  for i = 0 to n - 1 do
    Sampler.add s ~time:(Column.get times i) (Column.get mids i)
  done;
  assert (Sampler.mean s 0 = 100.5);
  assert (Sampler.mean s 3 = 102.);

  let horizons = [| 1.; 10. |] in
  let m = Markout.create ~horizons in
  for i = 0 to Trades.length trades - 1 do
    Markout.add m ~time:(Trades.time trades i) ~price:(Trades.price trades i)
      ~size:(Trades.size trades i) ~side:(Trades.side trades i)
  done;
  Markout.resolve m ~times ~mids ~n;
  assert (Float_u.to_float (Markout.get m ~fill:2 ~horizon:1) = -2.);
  assert (Float_u.to_float (Markout.mean m ~side:Buy ~horizon:0) = 0.5);
  assert (Float_u.to_float (Markout.weighted_mean m ~side:Buy ~horizon:0) = 0.75);

  print_endline "side   seconds  fills    mean  weighted";
  List.iter (fun (name, side) ->
      Array.iteri (fun horizon seconds ->
          Printf.printf "%-4s   %7.0f  %5d  %6.2f  %8.2f\n" name seconds
            (Markout.count m ~side ~horizon)
            (Float_u.to_float (Markout.mean m ~side ~horizon))
            (Float_u.to_float (Markout.weighted_mean m ~side ~horizon)))
        horizons)
    ["buy", Trades.Buy; "sell", Trades.Sell]
