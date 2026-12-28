# Slice

Select trades in one chart, see them in the others, and check how often luck looks as good.

Add `tradecaml.slice` to `libraries` in your `dune` file.
This [example](../../examples/slice_example.ml) also uses
`stdlib_upstream_compatible` to read the unboxed sum as a float.

## What did we make when the spread was wide?

Two trades had a spread of at least two ticks. They lost four ticks in all.
The one buy lost six.

```ocaml
open Slice
module F = Stdlib_upstream_compatible.Float_u

let () =
  let spread = Axis.cuts [| 2. |] in
  let side = Axis.names [| "Buy"; "Sell" |] in
  let t = Charts.create ~bins:[| Axis.bins spread; Axis.bins side |] in
  let trade ticks side profit =
    Charts.add t ~outcome:profit [| Axis.bin spread ticks; side |]
  in
  trade 1. 0 4.;
  trade 2. 0 (-6.);
  trade 3. 1 2.;
  (* Spreads of two ticks or more. *)
  Charts.select t ~chart:0 ~first:1 ~last:1;
  let #{ rows; total; _ } : Charts.group = Charts.kept t in
  assert (rows = 2 && F.to_float total = -4.);
  let #{ rows; total; _ } : Charts.group = Charts.bar t ~chart:1 0 in
  assert (rows = 1 && F.to_float total = -6.)
```

## How it works

* **Axis** puts a value in a bar. Use equal widths, your own cuts, or names.
  An edge belongs to the bar on its right. Values outside a numeric range
  go in the end bars. A missing value (NaN) gives `-1`.
* **Charts** stores each trade once. A bar shows trades that pass the
  selections in all the other charts. Its own selection leaves it visible.
  `whole` ignores all selections. `kept` applies all of them.
* **Luck** slides the outcomes along the rows and wraps at the end.
  It keeps runs of wins and losses together. Each slide tries every range
  in each chart. It keeps the best range and tries to improve it in another
  chart, up to the number you selected. It scores a range by how far its
  average is from the overall average, in units of expected variation.
  If 9 of 199 slides score at least as high as yours, `chance` is
  (9 + 1) / (199 + 1), or 5%.

Call `Charts.focus` when the pointer enters a chart. One pass counts trades,
sums and sums of squares for each pair of bars in this chart and another.
Moving the selection then adds up table rows. It never reads the trades.
Adding a trade updates the tables. Switching charts builds them again.

## Limits

Use one or more charts, each with 1 to 255 bars numbered from zero.
Select one range per chart, including both ends. Use `-1` for an unknown bar.
That trade stays out of that chart. Selecting there also hides it elsewhere.

Add trades in time order. There is no edit or delete. Each block holds
4,096 rows. A row uses eight bytes for the outcome and one byte per chart.
Only the list of blocks needs copying as it grows. The bar tables take extra
space. Memory can run out well before the browser limit of 2,147,483,647 rows.
Use finite outcomes. Whole ticks add exactly while sums and sums of squares
stay below 2⁵³. Fractions can round differently when added in a different order.

`Luck.run` takes a row budget. Call it again to continue. Adding trades or
changing how many charts you select starts it over. It skips groups smaller
than 30 by default. It cannot cover a wider search than the one it makes.
A small chance does not prove a pattern will last. Slice draws no charts.

## Checks

Run `scripts/build.sh @test/slice/runtest @test/slice/js`.
Native and JavaScript tests compare each step with simple scans.
They cover 6,000 random chart changes, missing values, growth, bad inputs,
every axis width and hunts split into steps as small as one row.

The native test also hunts in 150 sets of 1,000 trades per case.
Outcomes have no link to the charts. We count how often 19 slides give a
chance of 5% or less. The ranges in brackets are 95% confidence intervals.
The JavaScript check uses 20 sets per case to keep it short.

| Trades | One chart | Up to two charts |
| --- | ---: | ---: |
| Independent | 3.3% [1.4–7.6] | 6.0% [3.2–11.0] |
| Runs of similar trades (0.90 correlation with the previous trade) | 0.7% [0.1–3.7] | 4.0% [1.8–8.5] |
| Longer runs (0.98) | 3.3% [1.4–7.6] | 5.3% [2.7–10.2] |
| Runs (0.90) with charts that share a daily pattern | 5.3% [2.7–10.2] | 3.3% [1.4–7.6] |

## Speed

Apple M4 Pro, native code, `scripts/bench.sh slice_bench`.
Six charts of 48 bars each. The tables and the buffer for scores were warm.
A word is eight bytes.

| Operation | Time | Words allocated |
| --- | ---: | ---: |
| Switch focus over 1 million trades | 33.4 ms | 0 |
| Move a 12-bar selection over those trades | 5.70 µs | 0 |
| Add one trade with focus set, including growth | 61.5 ns | 1.76 |
| One Luck round over 100,000 trades, one chart deep | 2.00 ms | 0 |
| Same, two charts deep | 3.09 ms | 0 |
