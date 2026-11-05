[← all libraries](../../README.md#libraries)

# `market` · `tradecaml.market`

Market data: bars, intervals, synthetic prices, order books and order flow.

| Module | What it is |
|---|---|
| [`Bars`](bars.mli) | Columnar OHLCV with O(log n) range extrema and an edit ring. |
| [`Interval`](interval.mli) | 1m … W intervals, bar alignment and resampling. |
| [`Gen`](gen.mli) | Deterministic synthetic prices: a geometric random walk with GARCH(1,1) volatility clustering. It's bit-for-bit the same natively and in JS. |
| [`Book`](book.mli) | Order-book depth over time for the liquidity heatmap: walls that sit, get pulled or are traded through, stored one byte per tick and merged into levels. |
| [`Footprint`](footprint.mli) | Bid/ask volume per price per bar. History is synthesised; live trades are classified by the tick rule. |

## OxCaml here

- `Bars.append`, `tick`, `price_range` and `volume_range` are `[@zero_alloc]`. `tick` writes columns directly, because `set`'s float arguments would be boxed.
- `Footprint.fill` (synthesis and row merging) is `[@zero_alloc]`. The synthesis is `[@inline]` so its floats stay unboxed.

## Interview topics it exercises

OHLCV aggregation and resampling; order-book mechanics; the tick rule (the fallback step of Lee–Ready trade classification); bid/ask imbalance; volatility clustering.
