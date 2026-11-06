[← all libraries](../../README.md#libraries)

# `ta` · `tradecaml.ta`

Technical indicators, computed incrementally.

| Module | What it is |
|---|---|
| [`Indicator`](indicator.mli) | SMA, EMA, Bollinger, RSI (Wilder), MACD and daily VWAP, with TradingView's definitions. Each output is a bar-indexed `Series`, recomputed from the first bar that changed. |

## Scope

Most named indicators are variations on a few cores:
- weighted averages
- smoothed change
- centre ± dispersion
- rolling extremes
- smoothed true range
- volume- or sign-weighted sums

The next work here is exposing those cores as composable building blocks:
rolling windows, EMA/RMA, rolling min/max (a monotonic deque), true range
and standard deviation. It isn't adding more named indicators. The six
above stay for TradingView compatibility. See [scope](../../docs/scope.md).

## OxCaml here

- `sma`, `ema`, `recompute` and `advance` are `[@zero_alloc]`; `window_sum` returns `float#`. A live tick costs one step per output.

## Interview topics it exercises

Streaming and online algorithms (rolling windows, exponential smoothing, Wilder's RSI); incremental recomputation after edits and backfills.
