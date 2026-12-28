[← everything in tradecaml](../../README.md#libraries)

# `micro`: see what happened around each trade

Find the price just before a trade, see which way it moved afterwards, or measure how
much buying and selling there was. You can use these calculations on [market data](../md/README.md)
without a chart.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.micro` to
`libraries` in your `dune` file.

[This example](../../examples/micro_example.ml) opens `Colstore`, `Md` and `Micro`.
`times` and `mids` are columns from a `Series` with `n` rows. The mid is halfway between
the best buy and sell prices. Here it was 101 at second 1.5.

```ocaml
let cursor = Asof.create () in
let i = Asof.find cursor times ~n (Float_u.of_float 1.5) in
assert (i = 1 && Column.get mids i = 101.);
```

**Pass the actual number of filled rows, including history added at the front.**
[Columns](../colstore/column.mli) don’t store a length. Passing too large a number is
unsafe. You supply times in seconds since 1970. Times may repeat but can’t go backwards.

| Name | What it does |
|---|---|
| [`Asof`](asof.mli) | Finds the last price at or before a given time |
| [`Sampler`](sampler.mli) | Turns irregular updates into regular rows, such as one per second |
| [`Markout`](markout.mli) | Measures how far the price moved for or against you after a trade |
| [`Flow`](flow.mli) | Counts how much buyers and sellers traded in each time interval |
| [`Vwap`](vwap.mli) | Finds the average trade price, giving bigger trades more weight |
| [`Trade_bars`](trade_bars.mli) | Starts a new bar after enough trades, units or money have changed hands |
| [`Sweeps`](sweeps.mli) | Groups consecutive trades started by the same side close together in time |
| [`At_price`](at_price.mli) | Counts how much traded at each price during a trading session |

## Look up a price

`Asof.find` takes the last row in a tie. A time before the first row or a query of `NaN`
(not a number) gives `-1`. Source times must be in order and never `NaN`. There’s no
age limit and it never guesses a price between two readings.

Reuse the cursor, which remembers where you last looked, after adding rows at either end.
Pass the new length. Adjust any positions you kept if you added rows at the front.
For a whole sorted column, `Asof.join` walks both lists once and fills your integer array.

## Give each price the right amount of time

Here the mid is 100 for one second, 101 for the next, then 102 until second 10.
That makes the average for the first two seconds 100.5.

```ocaml
let s = Sampler.create ~width:2. () in
for i = 0 to n - 1 do
  Sampler.add s ~time:(Column.get times i) (Column.get mids i)
done;
assert (Sampler.mean s 0 = 100.5);
assert (Sampler.mean s 3 = 102.);
```

`Sampler` carries each value forward to the next event, splitting at interval edges.
`advance` moves time on without changing the value. Read the last value, highest, lowest
and average even in the current row. A new value counts towards highs and lows at once.
It counts towards the average only as time passes. `NaN` pauses both sum and elapsed
time until a value arrives. With no valid time the average is `NaN`.

It works out each edge from the starting time and row number, even for fractions of a
second. More than `max_gap` intervening rows (4,096 by default) leave a jump in time.
The next row still inherits the last value. Raise the limit or advance in steps if you
need every row. It can’t correct late arrivals.

## Measure the move after a trade

A fill is a trade on your order. Its markout compares your price with the mid a chosen
number of seconds later. A rise helps a buyer and a fall helps a seller. Give your own
side. This example treats the [trade list](../md/trades.mli) as your fills and assumes
you started each trade.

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

Call `resolve` after adding trades or price updates. Until the prices reach the target
time you get `NaN`. If they jump past it, the last price at or before it counts.
Record an outage as a `NaN` mid. Missing mids and unknown sides give `NaN` and stay out
of both averages and counts.

Another price at the latest time updates all results due then together. Once time moves
on, those totals are final. Reading one result takes the same time however many trades
there are. It keeps all fills and a result for each fill and delay. **Rebuild after a
correction or adding older rows in front.**

## Follow a list of trades

For `Flow`, `Vwap`, `Trade_bars` and `Sweeps`, add a batch to one tape, then call `update`
on each. [This example](../../examples/flow_example.ml) has two trades at the same time,
a quiet minute and a trade at a lower price.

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

After `Md.Trades.prepend` call `update` as usual. Even one older trade at the same time
changes `origin`. Replaying the tape picks up a new first direction and new bar boundaries.
`Vwap` starts at its chosen time. **Create fresh calculations when switching tapes.**

## Compare buying and selling

`Flow` adds up the trades that buyers started and the trades that sellers started. It also
tells you how much of the two it had to guess. Buys minus sells is the difference for that
row. Its running total is called cumulative volume delta, or CVD.

Use the reported side when known. Otherwise a rise counts as a buy, a fall as a sale and
no change keeps the last direction, initially buy. Even trades with a known side, zero
size or a time before the chart inform the price direction. `anchor` affects only CVD.
It includes trades from that second, even partway through a row. Empty rows carry CVD
forward.

Give the number of rows even for fixed intervals, so you control how many quiet minutes
to show. A trade on the right edge goes in the next row. Later trades wait until you
extend the range. To follow a chart, borrow its increasing start times.

```ocaml
let f = Flow.create ~anchor:session_open (Starts (Market.Bars.unsafe_time bars)) in
Flow.update f tape ~length:(Market.Bars.length bars)
```

Here the last row has no end. Add starts before updating `Flow`. Shortening the list
or splitting a row that already has trades triggers a replay. Call `Flow.rebuild` if
you edit starts or put older starts in front.

## Find the average price paid

VWAP means volume-weighted average price. `Vwap` keeps just that price, the spread around
it (population standard deviation) and total weight. Zero sizes have no weight. Both
price and spread are `NaN` until a positive amount trades.

To start each trading day afresh, call `Vwap.rebuild v tape ~anchor:new_open`.
Moving the start either way means finding it and reading every trade since then.

## Make bars by activity

`Trade_bars` closes a bar after a number of trades, a volume or a value (the sum of
price times size). The trade that takes it over stays whole, however large. The next
trade starts from zero. Even a zero-size trade counts and updates the first, highest,
lowest and last prices. Read the last row live and use `closed` to see if it’s final.

Several bars can start together, which [`Market.Bars`](../market/bars.mli) doesn’t allow.
These bars keep their times and use row numbers as keys. They have their own price and
volume columns, with no fast range lookup or chart adapter.

## Group trades that may be one order

A sweep can be one buyer taking several prices. By default `Sweeps` joins consecutive
trades with the same side and time. Set the gap to 0.5 seconds and buys at 0, 0.5 and 1
second still join because each gap counts separately. Unknown sides join only unknowns.
**Two orders can look like one.**

Read the first time, side, total size, first and last prices, VWAP and trade count.
Zero sizes count and can set either end price. VWAP is `NaN` until a positive size arrives.

[This example](../../examples/tape_example.ml) gives the columns to a newest-first
[table](../table/README.md). Buy is +1, sell −1 and unknown 0. Keep the columns read-only.
After each batch tell the table about a changed last row before placing new ones.
Adding history at the front may rewrite several rows and need a refresh. It can’t join
two existing groups, so the list never shrinks.

```ocaml
  let update () =
    S.update s tape;
    Source.set_length src (S.length s);
    Datatable.sync t ~first_edit:(S.first_edit s)
  in
```

## Count trades at each price

Use whole lots (units traded) and ticks (the smallest price step). Use `At_price.add`
per trade **or** `update` after each batch with the same tape and instrument. Don’t mix them.
Unknown sides add only to the total. Each count stops at `max_int`. A faraway price
costs just one block of 32 ticks. Each reader can check changed prices independently
as in [`Md.Depth`](../md/depth.mli).

`clear` starts a new session and keeps your place on the tape. Added history counts
unless you’ve cleared for a later session. Start fresh for a different instrument.
[See it in a ladder](../../examples/ladder_example.ml).

## Tests and speed

To keep small price differences, `Vwap` and `Sweeps` measure from the first price with
weight. [The VWAP test](../../test/micro/test_flow.ml) uses 20 million trades at
100,000 ± 1/128 with weights 1 and 3. On an Apple M4 Pro, `scripts/build.sh @test/micro/runtest`
gave the exact variance of 3/65,536 (0.0000457763671875). Subtracting the squared
average from the average of squares gave −1.28355.

[Sweep tests](../../test/micro/test_sweeps.ml) compare random batches and added history
with simple lists and a fresh run. They include a million trades a quarter point apart
at a price of a trillion.

With no new trades and the same rows of time, the four updates take the same time however
long the tape.
The release compiler checks them for new memory use apart from growing results and buffers.

One native run of `scripts/bench.sh flow_bench` on an Apple M4 Pro warmed up with two
million trades, then timed two million in one update. At 400 trades a second, four shared
each time and about half lacked a side. Times are nanoseconds per trade. Memory counts
include output growth and measuring, but leave out making the tape.

| Study | ns/trade | words/trade |
|---|---:|---:|
| Flow, one-second grid | 20.58 | 0.00820 |
| Flow, start column | 20.73 | 0.00820 |
| Vwap | 5.88 | 0.00001 |
| Sweeps, same timestamp | 31.92 | 5.03648 |
| Trade_bars, 100 prints | 16.67 | 0.11557 |
| Trade_bars, 500 units | 18.23 | 0.11557 |
| Trade_bars, 50 million notional | 17.70 | 0.11557 |
