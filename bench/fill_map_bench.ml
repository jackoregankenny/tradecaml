(* JOBS=2 scripts/bench.sh fill_map_bench *)
module M = Ui.Fill_map

let measure label n f =
  Gc.full_major ();
  let words = Gc.allocated_bytes () and start = Unix.gettimeofday () in
  for _ = 1 to n do f () done;
  let elapsed = Unix.gettimeofday () -. start and bytes = Gc.allocated_bytes () -. words in
  Printf.printf "%-42s %9.3f ms/op   %12.3f words/op\n%!" label
    (elapsed *. 1000. /. float n) (bytes /. (float n *. float (Sys.word_size / 8)))

let () =
  let market = Hindsight_market.create () in
  let m = market.map in
  measure "preload 115200 Lob events" 1 (fun () -> Hindsight_market.run market 115200);
  let columns = 1400 and rows = 200 in
  let dst = Array.make (columns * rows) 0 in
  let start = M.time m 0 in
  let raster mode =
    let stop = M.time m (M.length m - 1) in
    fun () -> M.raster m ~mode ~start ~stop ~low:9900 ~columns ~rows ~dst
  in
  raster Outcome ();
  let low = ref max_int and high = ref min_int in
  for i = 1 to M.length m - 1 do
    low := Int.min !low (M.bid m i); high := Int.max !high (M.ask m i)
  done;
  Printf.printf "preload touch %d..%d, cells with fills %d/%d\n%!" !low !high
    (Array.fold_left (fun n x -> n + Bool.to_int (x <> M.blank)) 0 dst) (Array.length dst);
  Hindsight_market.run market (1_000_000 - M.length m);
  raster Outcome ();
  measure "1M events, 1400 x 200 outcome" 30 (raster Outcome);
  measure "1M events, 1400 x 200 wait" 30 (raster Wait);
  let stop = M.time m (M.length m - 1) and stats = Array.init 6 (fun _ -> M.stats ()) in
  let table start () =
    M.by_distance m ~start ~stop ~patience:30. ~side:Buy ~dst:stats;
    M.by_distance m ~start ~stop ~patience:30. ~side:Sell ~dst:stats
  in
  measure "by_distance, both sides x 6, last 120s" 30 (table (stop -. 120.));
  measure "by_distance, both sides x 6, 1M events" 2 (table start)
