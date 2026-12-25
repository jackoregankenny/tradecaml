(* scripts/bench.sh micro_bench. Times and quotes are generated up front.
   Count allocations in both heaps, subtracting promotions counted twice. *)
open Colstore
open Micro

let run name n f =
  Gc.full_major ();
  let minor0, promoted0, major0 = Gc.counters () in
  let start = Unix.gettimeofday () in
  f ();
  let elapsed = Unix.gettimeofday () -. start in
  let minor, promoted, major = Gc.counters () in
  let words = minor -. minor0 +. major -. major0 -. (promoted -. promoted0) in
  Printf.printf "%-35s %7.2f ns/op  %8.4f words/op  (%7.4f minor)\n%!"
    name (elapsed *. 1e9 /. float_of_int n) (words /. float_of_int n) ((minor -. minor0) /. float_of_int n)

let () =
  let n = 500_000 in
  let times = Column.create () and mids = Column.create () in
  Column.reserve times n;
  Column.reserve mids n;
  for i = 0 to n - 1 do
    Column.set times i (1_798_000_000. +. float_of_int (i / 2) /. 100.);
    Column.set mids i (100. +. float_of_int (i mod 23) /. 100.)
  done;
  let cursor = Asof.create () and dst = Array.make n 0 in
  run "Asof.find, sequential" n (fun () ->
      for i = 0 to n - 1 do
        dst.(i) <- Asof.find cursor times ~n (Float_u.of_float (Column.get times i))
      done);
  assert (dst.(0) = 1);
  run "Asof.join, per query" n (fun () -> Asof.join times ~n ~queries:times ~m:n ~dst);
  assert (dst.(n - 1) = n - 1);
  let s = Sampler.create ~width:0.1 () in
  run "Sampler.add, 20 events/bucket" n (fun () ->
      for i = 0 to n - 1 do Sampler.add s ~time:(Column.get times i) (Column.get mids i) done);
  assert (Sampler.length s = n / 20);
  let m = Markout.create ~horizons:[| 1.; 10.; 60. |] in
  run "Markout.add + resolve, 3 horizons" n (fun () ->
      for i = 0 to n - 1 do
        let side = if i land 1 = 0 then Md.Trades.Buy else Sell in
        Markout.add m ~time:(Column.get times i) ~price:100. ~size:1. ~side;
        Markout.resolve m ~times ~mids ~n:(i + 1)
      done);
  assert (Markout.count m ~side:Buy ~horizon:2 = (n / 2) - 6000)
