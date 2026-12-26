(* scripts/bench.sh ui_bench
   Warm a populated book and trade pages. Each frame applies the stated
   number of changes (four depth updates per print), then syncs once.
   The price path is precomputed and stays inside the window. *)
open Md
open Micro
open Ui

let run group changes =
  let d = Depth.create () and traded = At_price.create () in
  let side p = if p <= 0 then Depth.Bid else Ask in
  for p = -29 * group to 31 * group - 1 do
    Depth.set d ~side:(side p) ~price:p ~size:1;
    At_price.add traded ~price:p ~side:Buy ~size:1
  done;
  let t = Ladder.create ~rows:60 ~group ~traded d in
  let rng = Random.State.make [| group |] in
  let prices = Array.init 4096 (fun _ -> Random.State.int rng (60 * group) - 29 * group) in
  let batch frames =
    let i = ref 0 in
    for _ = 1 to frames do
      for _ = 1 to changes do
        let price = prices.(!i land 4095) in
        if !i mod 5 = 0 then
          At_price.add traded ~price ~size:1 ~side:(if price <= 0 then Sell else Buy)
        else Depth.set d ~price ~size:(!i + 2) ~side:(side price);
        incr i
      done;
      Ladder.sync t
    done
  in
  batch 1000;
  let frames = 100_000 in
  let minor, promoted, major = Gc.counters () in
  let start = Unix.gettimeofday () in
  batch frames;
  let elapsed = Unix.gettimeofday () -. start in
  let minor', promoted', major' = Gc.counters () in
  let words = minor' -. minor +. (major' -. major) -. (promoted' -. promoted) in
  Printf.printf "group %2d   %3d changes   %8.1f ns/frame   %.5f words/frame\n%!"
    group changes (elapsed *. 1e9 /. float frames) (words /. float frames)

let () =
  print_endline "60 rows, 100000 frames, depth and trade updates plus sync";
  List.iter (fun group -> List.iter (run group) [1; 5; 10; 50; 100; 200]) [1; 10]
