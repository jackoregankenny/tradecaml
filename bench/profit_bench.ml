(* scripts/bench.sh profit_bench. Precompute walk increments and query endpoints. *)
open Profit

let timed n f =
  let minor, promoted, major = Gc.counters () in
  let start = Unix.gettimeofday () in
  for i = 0 to n - 1 do f i done;
  let elapsed = Unix.gettimeofday () -. start in
  let minor', promoted', major' = Gc.counters () in
  let words = minor' -. minor +. (major' -. major) -. (promoted' -. promoted) in
  elapsed, words

(* The counter snapshots and clock themselves allocate a few words. *)
let _, overhead = timed 0 ignore

let measure name n f =
  let elapsed, words = timed n f in
  Printf.printf "%-32s %12.1f ns/op  %8.5f words/op\n%!" name
    (elapsed *. 1e9 /. float n) ((words -. overhead) /. float n)

(* Keep float arguments boxed before timing. A float array would box
   them on each read. The curve gets 32 updates per clock tick. *)
type tick = Tick of float * float

let curves rng n =
  Printf.printf "\n%d rows, 4 parts\n%!" n;
  let steps = Float.Array.init n (fun _ -> float (Random.State.int rng 21 - 10)) in
  let times = Array.init (n / 32) (fun i -> Tick (float i, 0.)) in
  let row = Array.make 4 0. in
  let live () = (Gc.stat ()).live_words in
  let before = live () in
  let t = Curve.create ~parts:4 in
  measure "record (including growth)" n (fun i ->
      let p = i land 3 in
      row.(p) <- row.(p) +. Float.Array.get steps i;
      let Tick (time, _) = times.(i lsr 5) in
      Curve.record t ~time row);
  let words = live () - before in
  Printf.printf "retained %.2f bytes/row\n%!" (float words *. float (Sys.word_size / 8) /. float n);
  let count = 100_000 in
  let first = Array.init count (fun _ -> Random.State.int rng n) in
  let last = Array.init count (fun i ->
      let a = first.(i) and b = Random.State.int rng n in
      first.(i) <- Int.min a b;
      Int.max a b)
  in
  measure "range" count (fun i -> let _ = Curve.range t ~first:first.(i) ~last:last.(i) in ());
  measure "worst_fall" count (fun i -> let _ = Curve.worst_fall t ~first:first.(i) ~last:last.(i) in ());
  measure "longest_below" count (fun i -> let _ = Curve.longest_below t ~first:first.(i) ~last:last.(i) in ());
  (* Keep the walk live across both heap snapshots. *)
  ignore (Sys.opaque_identity times);
  ignore (Sys.opaque_identity steps)

let () =
  let rng = Random.State.make [| 42 |] in
  List.iter (curves rng) [1_000_000; 10_000_000];
  let t = Ledger.create ~after:10. ~worth:[| 1. |] in
  let n = 1_000_000 in
  let ticks = Array.init n (fun i -> Tick (float i, float (100 + i mod 11))) in
  let price i =
    let Tick (time, mid) = ticks.(i) in
    Ledger.price t ~stock:0 ~time mid
  in
  let trade t i =
    let Tick (time, _) = ticks.(i) in
    Ledger.trade t ~stock:0 ~time ~lots:1. ~price:105. ~fee:1.
  in
  print_endline "\n1 stock, after 10 seconds";
  measure "Ledger.price" n price;
  let t = Ledger.create ~after:10. ~worth:[| 1. |] in
  Ledger.price t ~time:0. ~stock:0 100.;
  for _ = 1 to 11 do Ledger.trade t ~time:0. ~stock:0 ~lots:1. ~price:105. ~fee:1. done;
  measure "Ledger.trade (warm queue)" n (trade t)
