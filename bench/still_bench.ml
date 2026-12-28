(* scripts/bench.sh still_bench. *)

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

type day = Day of float

let () =
  let rng = Random.State.make [| 47 |] in
  let draw () = Random.State.float rng 2. -. 1. in
  let back = Float.Array.init 1000 (fun _ -> draw ()) in
  let live = Array.init 10_000 (fun _ -> Day (draw ())) in
  List.iter (fun n ->
      let t = Still.create back in
      let add t i = let Day x = live.(i) in Still.add t x in
      measure (Printf.sprintf "add first %d (with growth)" n) n (add t);
      let t = Still.create back and longest = ref 0. and row = ref 0 in
      for i = 0 to n - 1 do
        let start = Unix.gettimeofday () in
        add t i;
        let elapsed = Unix.gettimeofday () -. start in
        if elapsed > !longest then (longest := elapsed; row := i)
      done;
      Printf.printf "longest add %.1f us at row %d\n%!" (!longest *. 1e6) !row)
    [100; 1_000; 10_000];
  let t = Still.create back in
  (* Fill past a growth boundary, then stay in that buffer. *)
  for i = 0 to 4095 do let Day x = live.(i) in Still.add t x done;
  measure "add (warm, no growth)" 500 (fun i -> let Day x = live.(4096 + i) in Still.add t x);
  measure "wait" 1000 (fun _ -> ignore (Sys.opaque_identity (Still.wait t ~worse:0.2)))
