(* scripts/bench.sh stats_bench. One op is one sample, pair or output bar.
   Inputs and destinations are prepared before timing. *)
open Stats
open Colstore

let measure name n f =
  f ();
  Gc.full_major ();
  let words = Gc.allocated_bytes () and start = Unix.gettimeofday () in
  f ();
  let time = Unix.gettimeofday () -. start and bytes = Gc.allocated_bytes () -. words in
  Printf.printf "%-20s %7.2f ns/op  %.5f words/op\n%!" name
    (time *. 1e9 /. float_of_int n) (bytes /. float_of_int (Sys.word_size / 8) /. float_of_int n)

let () =
  let n = 2_000_000 and rng = Random.State.make [|42|] in
  let samples = Array.init n (fun _ -> Random.State.int rng (1 lsl Random.State.int rng 30)) in
  let h = Latency.create ~bits:10 ~limit:1_000_000_000 in
  measure "Latency.record" n (fun () -> Array.iter (Latency.record h) samples);
  assert (Latency.count h = 2*n);
  let ewm = Ewm.create ~half_life:20. and time = ref 0 in
  measure "Ewm.add_pair" n (fun () ->
    for i = 0 to n - 1 do
      incr time;
      Ewm.add_pair ewm ~at:(Float_u.of_float (float_of_int !time)) (Float_u.of_float (float_of_int samples.(i)))
        (Float_u.of_float (float_of_int i))
    done);
  assert (Float.is_finite (Float_u.to_float (Ewm.correlation ewm)));
  let n = 500_000 and p = 30 and first = 0 and from = 0 in
  let column f =
    let c = Column.create () in
    Column.reserve c n;
    for i = 0 to n - 1 do Column.set c i (f i) done;
    c
  in
  let close = column (fun i -> 100. +. float_of_int (samples.(i) mod 100) *. 0.01) in
  let open_ = column (fun i -> Column.get close (Int.max 0 (i-1))) in
  let high = column (fun i -> Float.max (Column.get open_ i) (Column.get close i) +. 0.1) in
  let low = column (fun i -> Float.min (Column.get open_ i) (Column.get close i) -. 0.1) in
  let dst = column (fun _ -> nan) in
  let measure name f =
    measure name n f;
    assert (Float.is_finite (Column.get dst (n-1)))
  in
  measure "close_to_close" (fun () ->
    Realised.close_to_close ~src:close ~dst ~first ~p ~periods_per_year:#252. ~from ~n);
  measure "parkinson" (fun () ->
    Realised.parkinson ~high ~low ~dst ~first ~p ~periods_per_year:#252. ~from ~n);
  measure "garman_klass" (fun () ->
    Realised.garman_klass ~open_ ~high ~low ~close ~dst ~first ~p ~periods_per_year:#252. ~from ~n);
  measure "yang_zhang" (fun () ->
    Realised.yang_zhang ~open_ ~high ~low ~close ~dst ~first ~p ~periods_per_year:#252. ~from ~n)
