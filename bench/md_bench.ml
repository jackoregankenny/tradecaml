(* Level-2 book update cost. A depth feed around a drifting mid: three
   quarters of the updates within 20 ticks of the touch, the rest out to
   500; a quarter of them remove a level; and when the mid moves, the
   levels it crossed are removed, as a venue's diff stream does. Generated
   up front so only the book is timed. Run:
     dune exec --root . --profile release bench/md_bench.exe -- [updates] *)
open Md
module Float_u = Colstore.Float_u

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 4_000_000 in
  let bid = Array.make n false and p = Array.make n 0 and q = Array.make n 0 in
  let r = Random.State.make [| 7 |] in
  let rnd k = Random.State.int r k in
  (* bids below [mid], asks at or above it *)
  let mid = ref 1_000_000 and i = ref 0 in
  let emit b price size = if !i < n then begin bid.(!i) <- b; p.(!i) <- price; q.(!i) <- size; incr i end in
  while !i < n do
    if rnd 40 = 0 then begin
      let d = rnd 5 - 2 in
      if d > 0 then for k = 0 to d - 1 do emit false (!mid + k) 0 done
      else for k = 1 to -d do emit true (!mid - k) 0 done;
      mid := !mid + d
    end;
    let b = rnd 2 = 0 in
    let off = if rnd 4 = 0 then 20 + rnd 480 else rnd 20 in
    let size = if rnd 4 = 0 then 0 else 1 + rnd 500 in
    emit b (if b then !mid - 1 - off else !mid + off) size
  done;
  let d = Depth.create () and batch = 1000 in
  let lat = Array.make (n / batch + 1) 0. in
  let time label from upto f =
    let nb = ref 0 in
    let w0 = Gc.minor_words () and (_, _, j0) = Gc.counters () and t0 = Unix.gettimeofday () in
    let i = ref from in
    while !i < upto do
      let s = Unix.gettimeofday () in
      for k = !i to Int.min upto (!i + batch) - 1 do f k done;
      lat.(!nb) <- (Unix.gettimeofday () -. s) *. 1e9 /. float_of_int batch;
      incr nb;
      i := !i + batch
    done;
    let t1 = Unix.gettimeofday () and w1 = Gc.minor_words () and (_, _, j1) = Gc.counters () in
    let a = Array.sub lat 0 !nb in
    Array.sort Float.compare a;
    let pct x = a.(Int.min (!nb - 1) (int_of_float (x *. float_of_int !nb))) in
    let m = upto - from in
    Printf.printf "  %s, %d ops: %.1f ns/op (1000-op batches: p50 %.1f, p99 %.1f, max %.0f ns), %.4f minor words/op, %.0f major words\n%!"
      label m ((t1 -. t0) *. 1e9 /. float_of_int m) (pct 0.5) (pct 0.99) a.(!nb - 1)
      ((w1 -. w0) /. float_of_int m) (j1 -. j0)
  in
  let set k = Depth.set d ~side:(if bid.(k) then Bid else Ask) ~price:p.(k) ~size:q.(k) in
  let sink = ref 0 in
  let read k =
    set k;
    sink := !sink + Depth.cum d Bid 10 + Depth.cum d Ask 10 + Depth.best_bid d
            + int_of_float (Float_u.to_float (Depth.imbalance d ~levels:10) *. 1000.)
  in
  let half = n / 2 in
  Printf.printf "md benchmark (Depth.set)\n%!";
  time "warm-up" 0 half set;
  Printf.printf "  steady state: %d bid and %d ask levels, best %d / %d, version %d\n%!"
    (Depth.levels d Bid) (Depth.levels d Ask) (Depth.best_bid d) (Depth.best_ask d) (Depth.version d);
  time "set" half n set;
  Depth.clean d;
  time "set + cum 10 a side + imbalance 10" half n read;
  Printf.printf "  (sink %d)\n" (!sink land 1)
