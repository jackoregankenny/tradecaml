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
| [`Gen`](gen.mli) | Made-up prices for tests and demos. They have quiet and busy spells like real ones, and are the same every time |
| [`Book`](book.mli) | How much was waiting to trade at each price over time, for the [heatmap](../../docs/chart-types.md#liquidity-heatmap) |
| [`Footprint`](footprint.mli) | How much was bought and sold at each price inside a bar, for the [footprint chart](../../docs/chart-types.md#footprint) |

Good to know:

- **Times are seconds since 1970, in UTC,** and must go up.
- **`Book` and the past bars in `Footprint` are made up for now.** Only live trades are real
  there. For a real order book, use [`md`](../md/README.md).
- A trade doesn’t say who started it, so `Footprint` guesses from the price: up means a
  buyer, down means a seller.
