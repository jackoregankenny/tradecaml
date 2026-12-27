(* scripts/bench.sh hindsight_bench. Generate a day with Lob before
   timing. Each incoming order's id is its birth event. *)
open Tradecaml
open Hindsight

let run name n f =
  Gc.full_major ();
  let minor0, promoted0, major0 = Gc.counters () in
  let start = Unix.gettimeofday () in
  f ();
  let elapsed = Unix.gettimeofday () -. start in
  let minor, promoted, major = Gc.counters () in
  let words = minor -. minor0 +. major -. major0 -. (promoted -. promoted0) in
  Printf.printf "%-32s %8.2f ns/op  %8.4f words/op  (%7.4f minor)\n%!"
    name (elapsed *. 1e9 /. float_of_int n) (words /. float_of_int n) ((minor -. minor0) /. float_of_int n)

let n = 1_000_000
let width = 1200
let height = 200
let low = 9_900

let () =
  let book = Lob.create () and rng = Random.State.make [| 91 |] in
  let draw k = Random.State.int rng k in
  let sides = Array.make n Buy and rests = Array.make n min_int and ends = Array.make (n + 1) 0 in
  let remaining = Array.make n 0 in
  let bids = Array.make n 0 and asks = Array.make n 0 and mid = ref 10_000 in
  for i = 0 to n - 1 do
    if draw 50 = 0 then mid := Int.max 9_920 (Int.min 10_080 (!mid + draw 5 - 2));
    let buy = draw 2 = 0 and price = !mid + draw 31 - 15 and qty = 1 + draw 20 in
    let side = if buy then Lob.Buy else Lob.Sell in
    sides.(i) <- (if buy then Buy else Sell);
    let traded = Lob.limit book ~id:i ~side ~price ~qty ~tif:Day in
    remaining.(i) <- qty - traded;
    if traded < qty then rests.(i) <- price;
    ends.(i + 1) <- Lob.trades book;
    bids.(i) <- Lob.best_bid book;
    asks.(i) <- Lob.best_ask book
  done;
  let h = create () in
  run "record, per event" n (fun () ->
      for i = 0 to n - 1 do
        ignore (begin_event h : int);
        for j = ends.(i) to ends.(i + 1) - 1 do
          let born = Lob.trade_maker book j in
          let side = sides.(born) and price = Lob.trade_price book j and lots = Lob.trade_qty book j in
          executed h ~side ~price ~born ~lots;
          resized h ~side ~price ~by:(-lots)
        done;
        if remaining.(i) > 0 then begin
          let side = sides.(i) and price = rests.(i) and lots = remaining.(i) in
          rested h ~side ~price ~lots;
          resized h ~side ~price ~by:lots
        end;
        touch h ~bid:bids.(i) ~ask:asks.(i)
      done);
  let ats = Array.init width (fun x -> x * (n - 1) / (width - 1)) in
  let cells = width * height in
  let dst = Array.make cells 0 and expected = Array.make cells 0 in
  let pointwise () =
    for y = 0 to height - 1 do
      for x = 0 to width - 1 do
        expected.(y * width + x) <- fill h ~at:ats.(x) ~side:Buy ~price:(low + y)
      done
    done
  in
  let grid () = raster h ~side:Buy ~ats ~low ~height ~dst in
  pointwise ();
  grid ();
  assert (dst = expected);
  let measure name reps f = run name (reps * cells) (fun () -> for _ = 1 to reps do f () done) in
  measure "fill, per query" 4 pointwise;
  measure "raster 1200 x 200, per cell" 20 grid;
  let queries name f =
    run name (4 * (width - 1) * height) (fun () ->
        for _ = 1 to 4 do
          for y = 0 to height - 1 do
            for x = 0 to width - 2 do
              dst.(y * width + x) <- f ats.(x) ats.(x + 1) (low + y)
            done
          done
        done)
  in
  queries "fill_after, per query" (fun at after price -> fill_after h ~at ~after ~side:Buy ~price);
  queries "fill_lots, per query" (fun at event price -> fill_lots h ~at ~event ~side:Buy ~price);
  queries "size, per query" (fun at _ price -> size h ~at ~side:Buy ~price)
