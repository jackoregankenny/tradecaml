## Flow, VWAP and activity bars

All three read one [trade tape](../md/trades.mli). Append a batch, then
call each study's `update`. With no new data that costs O(1). The release
build checks `[@zero_alloc]` on these paths, with the usual exceptions
for growing output columns and buffers.

From [flow_example.ml](../../examples/flow_example.ml), two prints at
the same time, a quiet minute and a downtick:

```ocaml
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
```

### Signed flow

[Flow](flow.mli) merges the tape with increasing bucket starts. Supply
the output length even for a fixed grid, so a chart can request quiet
minutes and control how much space a long gap takes. A trade at an
interval's right edge belongs to the next interval. On a fixed grid,
trades past the requested range wait for a later update.

To follow a chart, borrow its start times and pass the current row count:

```ocaml
let f = Flow.create ~anchor:session_open (Starts (Market.Bars.unsafe_time bars)) in
Flow.update f tape ~length:(Market.Bars.length bars)
```

The last chart bucket is open-ended. Publish starts before updating
flow. A late start that splits an occupied bucket, or a shorter grid,
causes a replay. Editing or prepending starts requires `Flow.rebuild`.

Each bucket has buy and sell size, their difference, inferred size and
cumulative volume delta (CVD). Explicit sides win. For unknown sides a
price rise means buy, a fall means sell, and an unchanged price retains
the last direction, initially buy as in Footprint. Even known sides,
zero sizes and trades before the chart inform the tick rule. An anchor
affects only CVD, counting prints from that second inclusive, even inside
a bucket. Empty rows carry the last CVD. Trailing empties read it directly
so each tick costs O(1) plus the number of new buckets added or crossed.

### Anchored VWAP

[Vwap](vwap.mli) keeps just the current price, population standard
deviation and weight. Zero sizes have no weight. Price and deviation
are NaN until a positive size arrives. Anchor at the session open and
call `Vwap.rebuild v tape ~anchor:new_open` on a session change. Moving
the anchor either way costs a binary search and a scan of the suffix.

Weighted Welford updates track the mean relative to the first weighted
price and accumulate squared deviations directly. This avoids losing
small spreads to subtraction of two numbers near the price squared.
The [test](../../test/micro/test_flow.ml) streams 20 million trades at
100,000 ± 1/128 with weights 1 and 3. The exact variance is 3/65,536.
On an Apple M4 Pro, `scripts/build.sh @test/micro/runtest` gave
0.0000457763671875 for the squared deviation and −1.28355 for the
naive weighted mean of squares minus the squared mean.

### Activity bars

[Trade_bars](trade_bars.mli) closes on a print count, volume, or notional
(sum of price times size). The crossing print stays whole, preserving
the reported print count and bounding work to one bar per trade even
for a block trade. The next bar starts from zero on the next print.
Zero sizes count and update OHLC. Read the last row live and check
`closed` to see whether it is final.

Several bars can start at the same instant, which [Market.Bars](../market/bars.mli)
forbids. The study keeps its own OHLCV columns and uses the row index
as the key, preserving the original timestamp. It supplies no range
pyramids or chart adapter.

### Loading history

After `Md.Trades.prepend`, call `Flow.rebuild f tape ~length`,
`Vwap.rebuild v tape` and `Trade_bars.rebuild bars tape` for the studies
in use. Do the same on switching tapes. Length and version alone cannot
distinguish a single prepended print from an append, and equal timestamps
are legal. A replay also picks up changes to the first tick direction
and all subsequent activity bar boundaries.

### Cost per new trade

One native run of `scripts/bench.sh flow_bench` on an Apple M4 Pro.
Each study processed two million warmup trades, then two million more in
one timed update. The tape has 400 trades per second with four prints at
each time and about half the sides unknown. The counters include output
growth and measurement overhead. Input construction is outside the timing.

| Study | ns/trade | words/trade |
|---|---:|---:|
| Flow, one-second grid | 21.75 | 0.00820 |
| Flow, start column | 21.25 | 0.00820 |
| Vwap | 5.95 | 0.00001 |
| Trade_bars, 100 prints | 15.55 | 0.11556 |
| Trade_bars, 500 units | 15.56 | 0.11556 |
| Trade_bars, 50 million notional | 15.40 | 0.11556 |
