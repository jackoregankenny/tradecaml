[← all libraries](../../README.md#libraries)

# `ta` · `tradecaml.ta`

Technical indicators, computed incrementally.

| Module | What it is |
|---|---|
| [`Indicator`](indicator.mli) | SMA, EMA, Bollinger, RSI (Wilder), MACD and daily VWAP, with TradingView's definitions. Each output is a bar-indexed `Series`, recomputed from the first bar that changed. |

## OxCaml here

- `sma`, `ema`, `recompute` and `advance` are `[@zero_alloc]`; `window_sum` returns `float#`. A live tick costs one step per output.

## Interview topics it exercises

Streaming and online algorithms (rolling windows, exponential smoothing, Wilder's RSI); incremental recomputation after edits and backfills.
