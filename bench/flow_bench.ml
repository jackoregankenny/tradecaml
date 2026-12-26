(* scripts/bench.sh flow_bench [trades]. Each study sees the same tape,
   one warm batch and one measured batch. Include output column growth
   but keep input generation out of both the clock and GC counters. *)
open Micro
module Trades = Md.Trades
module Column = Colstore.Column

let run n name update =
  let minor, promoted, major = Gc.counters () in
  let start = Unix.gettimeofday () in
  update ();
  let elapsed = Unix.gettimeofday () -. start in
  let minor', promoted', major' = Gc.counters () in
  let words = minor' -. minor +. (major' -. major) -. (promoted' -. promoted) in
  Printf.printf "%-24s %6.2f ns/trade  %.5f words/trade\n%!" name
    (elapsed *. 1e9 /. float_of_int n) (words /. float_of_int n)

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 2_000_000 in
  if n <= 0 || n > max_int / 2 then invalid_arg "expected a positive batch size <= max_int / 2";
  let tape = Trades.create () and starts = Column.create () and rng = Random.State.make [| 91 |] in
  let price = ref 100_000. in
  let batch () =
    let first = Trades.length tape in
    for i = first to first + n - 1 do
      let side = match Random.State.int rng 4 with 0 -> Trades.Buy | 1 -> Sell | _ -> Unknown in
      price := !price +. (float_of_int (Random.State.int rng 3 - 1) *. 0.01);
      let size = float_of_int (Random.State.int rng 11) in
      Trades.append tape ~time:(float_of_int (i / 4) *. 0.01) ~price:!price ~size ~side
    done
  in
  let length () = (Trades.length tape - 1) / 400 + 1 in
  Column.reserve starts (2 * n / 400 + 1);
  for i = 0 to 2 * n / 400 do Column.set starts i (float_of_int i) done;
  let flow buckets =
    let f = Flow.create buckets in
    fun () -> Flow.update f tape ~length:(length ())
  in
  let bars threshold =
    let b = Trade_bars.create threshold in
    fun () -> Trade_bars.update b tape
  in
  let v = Vwap.create ~anchor:0. in
  let sweeps = Sweeps.create () in
  let studies =
    [ "Flow fixed", flow (Fixed { start = 0.; step = 1. });
      "Flow starts", flow (Starts starts);
      "Vwap", (fun () -> Vwap.update v tape);
      "Sweeps", (fun () -> Sweeps.update sweeps tape);
      "Trade_bars trades", bars (Trades 100);
      "Trade_bars volume", bars (Volume 500.);
      "Trade_bars notional", bars (Notional 50_000_000.) ]
  in
  batch ();
  List.iter (fun (_, update) -> update ()) studies;
  batch ();
  Printf.printf "%d new trades per study, 400 trades/s, 50%% unknown\n%!" n;
  List.iter (fun (name, update) -> run n name update) studies
