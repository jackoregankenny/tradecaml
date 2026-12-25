(* The md library's hot paths. Depth feeds move around a drifting mid:
   three quarters of the updates within 20 levels of the touch, the rest
   out to 500; a quarter of them remove a level; and when the mid moves,
   the levels it crossed are removed, as a venue's diff stream does. Each
   feed is generated up front so only the library is timed; the first
   half warms the book and the second half is measured. Run:
     scripts/bench.sh md_bench [updates] *)
open Md
module Float_u = Colstore.Float_u

(* Monotonic nanoseconds, from bench/md_clock.c. *)
external now : unit -> (int[@untagged]) = "md_now_byte" "md_now" [@@noalloc]

type feed = { bid : bool array; price : int array; size : int array }

(* [spacing] ticks between levels: 1 for a dense book. Bids below [mid],
   asks at or above it. *)
let feed ~spacing n =
  let f = { bid = Array.make n false; price = Array.make n 0; size = Array.make n 0 } in
  let r = Random.State.make [| 7 |] and mid = ref 1_000_000 and i = ref 0 in
  let rnd k = Random.State.int r k in
  let emit b p q = if !i < n then begin f.bid.(!i) <- b; f.price.(!i) <- p * spacing; f.size.(!i) <- q; incr i end in
  let move d =
    if d > 0 then for k = 0 to d - 1 do emit false (!mid + k) 0 done else for k = 1 to -d do emit true (!mid - k) 0 done;
    mid := !mid + d
  in
  while !i < n do
    if rnd 40 = 0 then move (rnd 5 - 2);
    let b = rnd 2 = 0 and off = if rnd 4 = 0 then 20 + rnd 480 else rnd 20 in
    emit b (if b then !mid - 1 - off else !mid + off) (if rnd 4 = 0 then 0 else 1 + rnd 500)
  done;
  f

let sink = ref 0
let batch = 100

(* Total ns, ns per [batch] ops sorted, and minor and major words, for
   [op k] over k in [0, n). The counters start after [lat] is allocated. *)
let batched n op =
  let lat = Array.make (n / batch) 0 in
  let w0 = Gc.minor_words () and (_, _, j0) = Gc.counters () and t0 = now () in
  for b = 0 to (n / batch) - 1 do
    let s = now () in
    for k = b * batch to (b * batch) + batch - 1 do op k done;
    lat.(b) <- now () - s
  done;
  let t = now () - t0 and w = Gc.minor_words () -. w0 and (_, _, j1) = Gc.counters () in
  Array.sort Int.compare lat;
  (t, lat, w, j1 -. j0)

(* Every op timed alone, sorted. The clock ticks every 42 ns on Apple
   silicon, so this finds tails (a regrow, a long scan, the OS taking the
   core), not small differences. *)
let single n op =
  let lat = Array.make n 0 in
  for k = 0 to n - 1 do
    let s = now () in
    op k;
    lat.(k) <- now () - s
  done;
  Array.sort Int.compare lat;
  lat

let at lat x = lat.(Int.min (Array.length lat - 1) (int_of_float (x *. float_of_int (Array.length lat))))
let pct lat x = float_of_int (at lat x) /. float_of_int batch

(* [setup ()] builds fresh state and returns the op; it runs once for the
   batched pass and once more for the single-op pass, on the same data. *)
let run name n setup =
  let t, lat, w, j = batched n (setup ()) in
  let one = single n (setup ()) in
  Printf.printf "  %-42s %6.1f ns/op  p50 %5.1f  p99 %5.1f | one op p99.9 %4d, worst %6d ns | %.4f minor, %.0f major words\n%!"
    name (float_of_int t /. float_of_int n) (pct lat 0.5) (pct lat 0.99) (at one 0.999) (at one 1.) (w /. float_of_int n) j

(* A book warmed on the first half of [f]; the op applies update
   [half + k], then [read]. *)
let book ?(read = fun _ -> ()) f () =
  let d = Depth.create () and half = Array.length f.price / 2 in
  let set k = Depth.set d ~side:(if f.bid.(k) then Bid else Ask) ~price:f.price.(k) ~size:f.size.(k) in
  for k = 0 to half - 1 do set k done;
  fun k -> set (half + k); read d

let cums d =
  let imb = Float_u.to_float (Depth.imbalance d ~levels:10) in
  sink := !sink + Depth.cum d Bid 10 + Depth.cum d Ask 10 + Depth.best_bid d + int_of_float (imb *. 1000.)

(* Thirty levels a side, as a ladder draws them: walking with [next], and
   by index with [level], which rescans from the best each time. *)
let ladder_next d =
  List.iter
    (fun (s : Depth.side) ->
      let p = ref (Depth.level d s 0) in
      for _ = 1 to 30 do sink := !sink + Depth.size d s !p; p := Depth.next d s !p done)
    [ Bid; Ask ]

let ladder_level d =
  List.iter (fun (s : Depth.side) -> for k = 0 to 29 do sink := !sink + Depth.size d s (Depth.level d s k) done) [ Bid; Ask ]

(* The feed adapter's path: venue floats to ticks and lots, then set. *)
let adapter f () =
  let es = Instrument.make ~symbol:"ES" ~tick:0.25 ~lot:1. () and n = Array.length f.price in
  let px = Float.Array.init n (fun k -> Instrument.of_ticks es f.price.(k)) in
  let qty = Float.Array.init n (fun k -> Instrument.of_lots es f.size.(k)) and d = Depth.create () and half = n / 2 in
  let set k =
    Depth.set d ~side:(if f.bid.(k) then Bid else Ask) ~price:(Instrument.to_ticks es (Float.Array.get px k))
      ~size:(Instrument.to_lots es (Float.Array.get qty k))
  in
  for k = 0 to half - 1 do set k done;
  fun k -> set (half + k)

let append () =
  let t = Trades.create () in
  fun k -> Trades.append t ~time:(float_of_int k *. 1e-3) ~price:100. ~size:1. ~side:Buy

(* Binary search over [n] trades, at random times. *)
let search n () =
  let t = Trades.create () and r = Random.State.make [| 9 |] in
  for k = 0 to n - 1 do Trades.append t ~time:(float_of_int k *. 1e-3) ~price:100. ~size:1. ~side:Sell done;
  let q = Float.Array.init n (fun _ -> Random.State.float r (float_of_int n *. 1e-3)) in
  fun k -> sink := !sink + Trades.lower_bound t (Float_u.of_float (Float.Array.get q k))

(* Time complete ten-level diffs, then just the snapshot commit
   that replays a batch. All three passes use the same dense feed.
   Preparing a snapshot or buffer is outside each timed interval. *)
type phase = Live | Buffer | Replay

let resync f n phase =
  let width = 10 and messages = 100 in
  let levels = width * messages in
  let t = Resync.create ~messages ~levels (Depth.create ()) in
  let fill offset =
    for i = 1 to messages do
      Resync.diff t ~first:i ~last:i;
      for k = offset + ((i - 1) * width) to offset + (i * width) - 1 do
        Resync.level t (if f.bid.(k) then Bid else Ask) ~price:f.price.(k) ~size:f.size.(k)
      done;
      Resync.commit t
    done
  in
  let pass offset =
    Resync.reset t;
    (match phase with
     | Live -> Resync.snapshot t ~seq:0; Resync.commit t
     | Buffer -> ()
     | Replay -> fill offset; Resync.snapshot t ~seq:0);
    let start = now () in
    (match phase with Live | Buffer -> fill offset | Replay -> Resync.commit t);
    let elapsed = now () - start in
    (match phase with
     | Live | Replay -> assert (Resync.synced t && Resync.seq t = messages)
     | Buffer -> assert (Resync.buffered t = messages));
    elapsed
  in
  let batches = n / levels in
  if n >= levels then begin
    for i = 0 to batches - 1 do ignore (pass (i * levels)) done;
    let elapsed = ref 0 and w0 = Gc.minor_words () and (_, _, j0) = Gc.counters () in
    for i = 0 to batches - 1 do elapsed := !elapsed + pass (n + i * levels) done;
    let w = Gc.minor_words () -. w0 and (_, _, j1) = Gc.counters () in
    let count = float_of_int (batches * levels) in
    let name = match phase with Live -> "synced" | Buffer -> "buffering" | Replay -> "replay" in
    Printf.printf "  Resync %-12s (100 x 10 levels) %6.2f ns/level | %.5f minor, %.5f major words/level (%.0f minor total)\n%!"
      name (float_of_int !elapsed /. count) (w /. count) ((j1 -. j0) /. count) w
  end

let retry () =
  let samples = Float.Array.init 256 (fun i -> float_of_int i /. 256.) in
  fun k ->
    let delay = Retry.delay Retry.default ~attempt:(k land 7) ~rand:(Float.Array.get samples (k land 255)) in
    sink := !sink + int_of_float (delay *. 1000.)

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 4_000_000 in
  let dense = feed ~spacing:1 n and sparse = feed ~spacing:75 n and m = n / 2 in
  Printf.printf "md benchmark: %d timed ops each, batches of %d\n%!" m batch;
  run "Depth.set" m (book dense);
  run "Depth.set, levels 75 ticks apart" m (book sparse);
  run "set + cum 10 a side + imbalance 10" m (book ~read:cums dense);
  run "set + 30-level ladder a side, by next" m (book ~read:ladder_next dense);
  run "set + 30-level ladder a side, by level k" m (book ~read:ladder_level dense);
  run "to_ticks + to_lots + set" m (adapter dense);
  List.iter (resync dense m) [ Live; Buffer; Replay ];
  run "Retry.delay, attempts 0 to 7" m retry;
  run "Trades.append" m append;
  run "Trades.lower_bound, 2M trades" m (search m);
  Printf.printf "  (sink %d)\n" (!sink land 1)
