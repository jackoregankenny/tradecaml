(* Matching-engine throughput. A stream of orders around a drifting mid:
   60% limits (a quarter of them crossing), 25% cancels, 10% amends, 5%
   market orders, generated up front so only the book is timed. Run:
     scripts/bench.sh lob_bench 4000000 *)
open Tradecaml

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 2_000_000 in
  let kind = Array.make n 0 and a = Array.make n 0 and p = Array.make n 0 and q = Array.make n 0 in
  let r = Gen.rng 11l in
  let rnd k = int_of_float (Gen.next r *. float_of_int k) in
  let mid = ref 100_000 and next = ref 0 in
  for i = 0 to n - 1 do
    if rnd 50 = 0 then mid := !mid + rnd 5 - 2;
    let u = rnd 100 in
    if u < 60 then begin
      incr next;
      kind.(i) <- 0;
      a.(i) <- !next;
      (* Buys below the mid and sells above it, a quarter crossing. *)
      let buy = rnd 2 = 0 and off = rnd 40 - (if rnd 4 = 0 then 10 else 0) in
      p.(i) <- (if buy then !mid - 1 - off else !mid + 1 + off);
      q.(i) <- (if buy then 1 + rnd 100 else -(1 + rnd 100))
    end
    else if u < 85 then (kind.(i) <- 1; a.(i) <- !next - rnd 2000)
    else if u < 95 then (kind.(i) <- 2; a.(i) <- !next - rnd 2000; p.(i) <- !mid + rnd 60 - 30; q.(i) <- 1 + rnd 100)
    else (incr next; kind.(i) <- 3; a.(i) <- !next; q.(i) <- (if rnd 2 = 0 then 1 + rnd 200 else -(1 + rnd 200)))
  done;
  let run b i =
    (match kind.(i) with
    | 0 ->
        let side = if q.(i) > 0 then Lob.Buy else Lob.Sell in
        ignore (Lob.limit b ~id:a.(i) ~side ~price:p.(i) ~qty:(abs q.(i)) ~tif:Day : int)
    | 1 -> ignore (Lob.cancel b ~id:a.(i) : bool)
    | 2 -> ignore (Lob.amend b ~id:a.(i) ~price:p.(i) ~qty:q.(i) : int)
    | _ -> ignore (Lob.market b ~id:a.(i) ~side:(if q.(i) > 0 then Lob.Buy else Lob.Sell) ~qty:(abs q.(i)) : int));
    if Lob.trades b > 10_000 then Lob.clear_trades b
  in
  (* One book over the whole stream: the first half grows it (pool,
     ladder, id table, trade buffer), the second is the steady state. *)
  let replay name =
    let b = Lob.create () and half = n / 2 and batch = 1000 in
    let time from upto =
      let lat = Frame_stats.create ((upto - from) / batch + 1) in
      let w0 = Gc.minor_words () and t0 = Unix.gettimeofday () in
      let i = ref from in
      while !i < upto do
        let s = Unix.gettimeofday () in
        for k = !i to Int.min upto (!i + batch) - 1 do run b k done;
        Frame_stats.add lat ((Unix.gettimeofday () -. s) *. 1e9 /. float_of_int batch);
        i := !i + batch
      done;
      let t1 = Unix.gettimeofday () and w1 = Gc.minor_words () in
      let s = Frame_stats.summary lat and m = upto - from in
      Printf.printf "  %d ops: %.1f M ops/s, %.0f ns/op (1000-op batches: p50 %.0f, p99 %.0f, max %.0f ns), %.4f words/op\n%!"
        m (float_of_int m /. (t1 -. t0) /. 1e6) ((t1 -. t0) *. 1e9 /. float_of_int m) (s.p50 *. 1.) (s.p99 *. 1.) (s.max *. 1.)
        ((w1 -. w0) /. float_of_int m)
    in
    Printf.printf "lob benchmark (%s)\n  warm-up:\n%!" name;
    time 0 half;
    Printf.printf "  steady state (%d resting):\n%!" (Lob.orders b);
    time half n
  in
  replay "drifting mid";
  (* Same matches, 4096 ticks apart. Keep generation out of both timings. *)
  for i = 0 to n - 1 do p.(i) <- (p.(i) - 100_000) * 4096 done;
  replay "sparse"
