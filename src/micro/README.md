# Microstructure studies

`Micro` works on [market data](../md/README.md) and
[float columns](../colstore/column.mli), without a chart or a clock of
its own. Times are nondecreasing Unix seconds and can repeat. Columns
have no length, so pass the number of populated rows, including any
history at the front. A length larger than the available data is unsafe.

The snippets come from [micro_example.ml](../../examples/micro_example.ml).
It opens `Colstore`, `Md` and `Micro`, reads `times` and `mids` from a
`Series` of length `n`, and treats a trade tape as the trader's fills.

## [Asof](asof.mli)

Find the last quote at or before a trade. A tie goes to the last row,
and a NaN query or a query before the first quote gives `-1`. Source
times must be ordered and cannot contain NaNs.

```ocaml
let cursor = Asof.create () in
let i = Asof.find cursor times ~n (Float_u.of_float 1.5) in
assert (i = 1 && Column.get mids i = 101.);
```

The cursor checks its previous index, doubles the search range on forward
jumps and uses binary search to finish or move backwards. Reuse it after
appends and prepends with the new length. Rebase any indices you kept
yourself after a prepend. For a whole sorted column, `Asof.join` walks
both inputs once and writes into an existing int array. Neither API
interpolates or sets a maximum quote age.

## [Sampler](sampler.mli)

Turn irregular events into one row per bucket. Here the mid is 100 for
the first second and 101 for the second. It then stays at 102 until
second 10, including all of bucket 3.

```ocaml
let s = Sampler.create ~width:2. () in
for i = 0 to n - 1 do
  Sampler.add s ~time:(Column.get times i) (Column.get mids i)
done;
assert (Sampler.mean s 0 = 100.5);
assert (Sampler.mean s 3 = 102.);
```

Each event integrates the previous value up to the event time, splitting
at bucket edges. `advance` does the same without changing the value.
The forming row exposes the last value, extrema and mean so far. A new
event counts towards extrema immediately. Its weight in the mean grows
only as time passes. NaN stops the integral and its clock until the next
value. Without any valid elapsed time the mean is NaN.

Edges are recomputed from the origin and bucket number, including at the
Unix epoch with subsecond widths. The estimate from division is checked
against the actual edges. A gap of more than `max_gap` intervening rows
(default 4096) leaves a jump in the time column. The next row still
inherits the previous value. Use a larger limit or advance in steps
when a dense grid matters. There is no late-event correction.

## [Markout](markout.mli)

Measure the signed move from each fill price to the as-of mid at a
horizon in seconds. A rise helps a buyer, a fall helps a seller. Supply
the trader's side. The example assumes the trader was the aggressor.

```ocaml
let horizons = [| 1.; 10. |] in
let m = Markout.create ~horizons in
for i = 0 to Trades.length trades - 1 do
  Markout.add m ~time:(Trades.time trades i) ~price:(Trades.price trades i)
    ~size:(Trades.size trades i) ~side:(Trades.side trades i)
done;
Markout.resolve m ~times ~mids ~n;
assert (Float_u.to_float (Markout.get m ~fill:2 ~horizon:1) = -2.);
assert (Float_u.to_float (Markout.mean m ~side:Buy ~horizon:0) = 0.5);
assert (Float_u.to_float (Markout.weighted_mean m ~side:Buy ~horizon:0) = 0.75);
```

Call `resolve` after adding fills or appending quotes. A result stays
NaN until the mid feed reaches or passes the target. If quotes jump
over it, use the last quote at or before the target. To signal an
outage, append a NaN mid. Missing mids and unknown sides give NaN and
are excluded from both means and counts.

Each horizon has an as-of cursor and a position in the fill tape.
Targets exactly at the latest quote time share a running subtotal,
so another quote at that time reprices the whole group in constant
time. Once the feed moves on, the group joins the permanent totals.
Reads are constant time. The study retains its fill history and one
result per fill and horizon. Rebuild after a prepend or correction.

## Flow, VWAP, activity bars and sweeps

All four read one [trade tape](../md/trades.mli). Append a batch, then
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

### Sweeps

[Sweeps](sweeps.mli) groups consecutive prints by aggressor side. The
default gap is zero, so a buy across several levels at one timestamp
appears as one row. With a 0.5 s gap, buys at 0, 0.5 and 1 s still form
one row. Each print is compared with its predecessor. Unknowns join only
other unknowns. Two orders can appear as one if the feed gives them the
same side and time.

Each row holds the first time, side, total size, first and last prices,
volume-weighted price and number of prints. Zero sizes count and can set
the endpoints. VWAP is NaN until a positive size arrives. The live row
keeps its mean relative to its first weighted price. The
[tests](../../test/micro/test_sweeps.ml) compare random batches and
prepends with both list grouping and a fresh study, and check a million
prints a quarter point apart at a price of a trillion.

[tape_example.ml](../../examples/tape_example.ml) gives the numeric columns
directly to a newest-first [table](../table/README.md). Side displays
as +1 for buy, -1 for sell and 0 for unknown. Treat the columns as
read-only. After every batch, notify the table of a changed last row
before placing any new rows. A prepend may rewrite several rows, which
requires a refresh. It cannot remove a boundary between existing prints,
so the source length never shrinks.

```ocaml
  let update () =
    S.update s tape;
    let n = Source.length src and first = S.first_edit s in
    Source.set_length src (S.length s);
    if first < n - 1 then Datatable.refresh t
    else begin
      if first < n then Datatable.changed t first;
      Datatable.appended t
    end
  in
```

### Loading history

After `Md.Trades.prepend`, call the usual `update`. Flow, Vwap,
Trade_bars and Sweeps notice that `Md.Trades.origin` moved, even for one print at
the same timestamp. Replaying picks up changes to the first tick direction
and all subsequent activity bar boundaries. Vwap starts at its anchor.
Keep each study on one tape and create a fresh study when switching tapes.

### Cost per new trade

One native run of `scripts/bench.sh flow_bench` on an Apple M4 Pro.
Each study processed two million warmup trades, then two million more in
one timed update. The tape has 400 trades per second with four prints at
each time and about half the sides unknown. The counters include output
growth and measurement overhead. Input construction is outside the timing.

| Study | ns/trade | words/trade |
|---|---:|---:|
| Flow, one-second grid | 20.58 | 0.00820 |
| Flow, start column | 20.73 | 0.00820 |
| Vwap | 5.88 | 0.00001 |
| Sweeps, same timestamp | 31.92 | 5.03648 |
| Trade_bars, 100 prints | 16.67 | 0.11557 |
| Trade_bars, 500 units | 18.23 | 0.11557 |
| Trade_bars, 50 million notional | 17.70 | 0.11557 |

## [At_price](at_price.mli)

Count session volume in integer lots at each tick. Feed individual prints
with `add`, or call `update` on one tape and instrument after
each batch. Unknown aggressors contribute only to the total. Each counter
saturates at `max_int`. A sorted directory maps traded 32-tick pages to
dense counters, so an outlier costs one page regardless of its distance.
Independent readers can check changed prices as with `Md.Depth`.

`clear` drops the pages but keeps the tape position for the next session.
History loaded in front joins the count unless a `clear` came after it.
Create a fresh study to change instruments. See
[ladder_example.ml](../../examples/ladder_example.ml) for a live reader.
