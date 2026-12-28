[← everything in tradecaml](../../README.md#libraries)

# `market`: price bars

Turns trades into bars: the first, highest, lowest and last price in each minute, hour or
day, and how much traded. The charts draw these.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.market` to
`libraries` in your `dune` file.

From [an example you can run](../../examples/bars_example.ml):

```ocaml
let bars = Bars.create () in
Bars.append bars ~time:0. ~open_:10. ~high:10. ~low:10. ~close:10. ~volume:1.;
Bars.tick bars ~price:12. ~volume:3.;
Bars.tick bars ~price:11. ~volume:2.;
assert (Bars.high bars 0 = 12. && Bars.close bars 0 = 11. && Bars.volume bars 0 = 6.);
Bars.append bars ~time:60. ~open_:11. ~high:15. ~low:9. ~close:14. ~volume:4.;
let five = Interval.resample (Minutes 5) bars in
assert (Bars.length five = 1 && Bars.high five 0 = 15. && Bars.volume five 0 = 10.)
```

`append` starts a bar. `tick` adds a trade to the last one.

| Name | What it is |
|---|---|
| [`Bars`](bars.mli) | The bars, and the highest and lowest price across any stretch of them |
| [`Interval`](interval.mli) | How long a bar lasts, from one minute to a week, and turning short bars into longer ones |
| [`Gen`](gen.mli) | Made-up bars, trades and orders for tests and demos |
| [`Book`](book.mli) | How much was waiting to trade at each price over time, for the [heatmap](../../docs/chart-types.md#liquidity-heatmap) |
| [`Footprint`](footprint.mli) | How much was bought and sold at each price inside a bar, for the [footprint chart](../../docs/chart-types.md#footprint) |

Bar times are seconds since 1970 in UTC and must go up. Trades can share a time.

`Footprint.record fp bars tape` counts new trades from [Trades](../md/trades.mli).
A bar starts at its time and ends when the next one starts. Earlier trades wait
for older bars. If you add history in front, the next call counts the tape again.
Only when a trade has no side do we guess from price changes. Give your market’s
own price step with `Footprint.create ~tick:0.25 ()` to see every price. Otherwise
it picks one from how far recent bars moved.

`Book.record book depth` takes one [Depth](../md/depth.mli) snapshot for the
current bar. Each price keeps the largest size seen during the bar. The latest
snapshot is also available on its own. Choose the price range when you create
the book. It stays fixed as you add bars.

Without trades there are no footprint rows. Without orders there’s no shading.
For made-up data use `Gen.synthetic_trades` and `Gen.synthetic_book` explicitly.
[See how to supply both to a chart](../../docs/api.md#trades-and-orders).
