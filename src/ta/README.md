[← everything in tradecaml](../../README.md#libraries)

# `ta`: indicators, and the parts to make your own

Moving averages, Bollinger bands, RSI, MACD and VWAP, worked out the way TradingView does.
When a price changes, only that bar is worked out again, however long the chart.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.ta` to
`libraries` in your `dune` file.

To put one on a chart, use `Chart.add_indicator chart (Rsi 14)`
([how](../../docs/api.md)). To use the parts on their own, from
[an example you can run](../../examples/bars_example.ml):

```ocaml
(* The average of the last three closes. *)
Kernel.sma ~src:closes ~dst:average ~first:0 ~p:3 ~from:0 ~n:5;
assert (Column.get average 4 = 4.);
(* The last price changed, so start from there. *)
Column.set closes 4 8.;
Kernel.sma ~src:closes ~dst:average ~first:0 ~p:3 ~from:4 ~n:5;
assert (Column.get average 4 = 5.)
```

| Name | What it is |
|---|---|
| [`Indicator`](indicator.mli) | The six ready-made ones, and `Custom` for yours |
| [`Kernel`](kernel.mli) | The parts: four kinds of moving average, spread around the average, highest and lowest of the last few bars, change, true range (how far a bar moved, gaps included) and running totals |

## Make your own

Most of the hundreds of indicators out there are a small twist on these few parts. So we
ship the parts and let you do the twist. This is ATR, the usual measure of how much a price
moves:

```ocaml
let atr p = Indicator.Custom {
  name = "ATR " ^ string_of_int p; outputs = [| ("ATR", Indicator.Line) |];
  hidden = 1; overlay = false; range = None; levels = [||]; warmup = p;
  compute = (fun b ~outs ~hidden ~from ~n ->
    Kernel.true_range ~high:(Bars.unsafe_high b) ~low:(Bars.unsafe_low b)
      ~close:(Bars.unsafe_close b) ~dst:hidden.(0) ~from ~n;
    Kernel.rma ~src:hidden.(0) ~dst:outs.(0) ~first:0 ~p ~from ~n) }
```

It gets everything the ready-made ones have: live prices, older bars added in front, its own
strip under the chart and a label. The tests build ATR, Stochastic, a weighted average and
OBV this way, and check them against the plain textbook sums.
[Why we don’t add more by name](../../docs/scope.md).
