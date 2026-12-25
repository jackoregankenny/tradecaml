(* Three prints, two occupied minutes and one empty minute. *)
open Micro

let () =
  let tape = Md.Trades.create () in
  Md.Trades.append tape ~time:0. ~price:100. ~size:2. ~side:Buy;
  Md.Trades.append tape ~time:0. ~price:102. ~size:1. ~side:Unknown;
  Md.Trades.append tape ~time:120. ~price:100. ~size:1. ~side:Unknown;

  let f = Flow.create (Fixed { start = 0.; step = 60. }) in
  Flow.update f tape ~length:3;
  assert (Flow.cvd f 0 = 3. && Flow.cvd f 1 = 3. && Flow.cvd f 2 = 2.);
  assert (Flow.inferred f 0 = 1. && Flow.sell f 2 = 1.);

  let v = Vwap.create ~anchor:0. in
  Vwap.update v tape;
  let mid = Vwap.price v and width = 2. *. Vwap.stdev v in
  let lower = mid -. width and upper = mid +. width in
  assert (mid = 100.5 && Float.abs (width -. Float.sqrt 3.) < 1e-12);
  assert (lower < 100. && upper > 102.);

  let bars = Trade_bars.create (Volume 3.) in
  Trade_bars.update bars tape;
  assert (Trade_bars.length bars = 2 && Trade_bars.closed bars 0);
  assert (Trade_bars.volume bars 1 = 1. && not (Trade_bars.closed bars 1))
