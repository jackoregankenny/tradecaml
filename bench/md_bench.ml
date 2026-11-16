(* Level-2 book update cost. A depth feed around a drifting mid: three
   quarters of the updates within 20 ticks of the touch, the rest out to
   500; a quarter of them remove a level; and when the mid moves, the
   levels it crossed are removed, as a venue's diff stream does. Generated
   up front so only the book is timed. Run:
     dune exec --root . --profile release bench/md_bench.exe -- [updates] *)
open Md
module Float_u = Colstore.Float_u

type feed = { bid : bool array; price : int array; size : int array }

(* Bids below [mid], asks at or above it. *)
let feed n =
  let f = { bid = Array.make n false; price = Array.make n 0; size = Array.make n 0 } in
  let r = Random.State.make [| 7 |] and mid = ref 1_000_000 and i = ref 0 in
  let rnd k = Random.State.int r k in
  let emit b p q = if !i < n then begin f.bid.(!i) <- b; f.price.(!i) <- p; f.size.(!i) <- q; incr i end in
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

let batch = 1000

let percentile sorted x = sorted.(Int.min (Array.length sorted - 1) (int_of_float (x *. float_of_int (Array.length sorted))))

(* Run [f k] for k in [from, upto), timing each batch, and print ns per op,
   batch percentiles and the words allocated. *)
let time label from upto f =
  let lat = Array.make ((upto - from + batch - 1) / batch) 0. in
  let w0 = Gc.minor_words () and (_, _, j0) = Gc.counters () and t0 = Unix.gettimeofday () in
  Array.iteri
    (fun b _ ->
      let s = Unix.gettimeofday () and lo = from + (b * batch) in
      for k = lo to Int.min upto (lo + batch) - 1 do f k done;
      lat.(b) <- (Unix.gettimeofday () -. s) *. 1e9 /. float_of_int batch)
    lat;
  let t1 = Unix.gettimeofday () and w1 = Gc.minor_words () and (_, _, j1) = Gc.counters () in
  Array.sort Float.compare lat;
  let m = float_of_int (upto - from) in
  Printf.printf "  %s, %d ops: %.1f ns/op (1000-op batches: p50 %.1f, p99 %.1f, max %.0f ns), %.4f minor words/op, %.0f major words\n%!"
    label (upto - from) ((t1 -. t0) *. 1e9 /. m) (percentile lat 0.5) (percentile lat 0.99)
    lat.(Array.length lat - 1) ((w1 -. w0) /. m) (j1 -. j0)

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 4_000_000 in
  let f = feed n and d = Depth.create () and sink = ref 0 and half = n / 2 in
  let set k = Depth.set d ~side:(if f.bid.(k) then Bid else Ask) ~price:f.price.(k) ~size:f.size.(k) in
  let read k =
    set k;
    let imb = Float_u.to_float (Depth.imbalance d ~levels:10) in
    sink := !sink + Depth.cum d Bid 10 + Depth.cum d Ask 10 + Depth.best_bid d + int_of_float (imb *. 1000.)
  in
  Printf.printf "md benchmark (Depth.set)\n%!";
  time "warm-up" 0 half set;
  Printf.printf "  steady state: best %d / %d\n%!" (Depth.best_bid d) (Depth.best_ask d);
  time "set" half n set;
  time "set + cum 10 a side + imbalance 10" half n read;
  Printf.printf "  (sink %d)\n" (!sink land 1)
