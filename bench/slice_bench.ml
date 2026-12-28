(* scripts/bench.sh slice_bench. Precompute the inputs. Change focus each
   time, then drag a 12-bar selection back and forth in the same chart. *)
open Slice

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

type trade = { bars : int array; outcome : float }

let () =
  let rng = Random.State.make [| 42 |] in
  let bars = Array.init 8192 (fun _ -> Array.init 6 (fun _ -> Random.State.int rng 48)) in
  let trades = Array.map (fun bars -> { bars; outcome = float (Random.State.int rng 201 - 100) }) bars in
  let add t i =
    let { bars; outcome } = trades.(i land 8191) in
    Charts.add t ~outcome bars
  in
  let create n =
    let t = Charts.create ~bins:(Array.make 6 48) in
    for i = 0 to n - 1 do add t i done;
    t
  in
  print_endline "6 charts of 48 bars";
  let t = create 1_000_000 in
  Charts.focus t ~chart:0;
  Charts.focus t ~chart:1;
  measure "focus (1M)" 30 (fun i -> Charts.focus t ~chart:(i mod 6));
  Charts.focus t ~chart:0;
  measure "move (1M)" 50_000 (fun i ->
      let first = i mod 37 in
      Charts.select t ~chart:0 ~first ~last:(first + 11));
  measure "add (focused, including growth)" 500_000 (add t);
  let sample = create 100_000 in
  Charts.select sample ~chart:1 ~first:0 ~last:11;
  let luck = Luck.create sample in
  Luck.run luck ~rows:100_000;
  measure "Luck round (100k, depth 1)" 200 (fun _ -> Luck.run luck ~rows:100_000);
  assert (Luck.rounds luck = 201);
  Charts.select sample ~chart:2 ~first:24 ~last:35;
  measure "Luck round (100k, depth 2)" 200 (fun _ -> Luck.run luck ~rows:200_000);
  assert (Luck.rounds luck = 200)
