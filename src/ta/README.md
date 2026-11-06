[← all libraries](../../README.md#libraries)

# `ta` · `tradecaml.ta`

Technical indicators, computed incrementally.

| Module | What it is |
|---|---|
| [`Kernel`](kernel.mli) | The cores: `sma`, `ema`, `rma`, `wma`, `stdev`, `highest`, `lowest`, `change`, `true_range` and `cumsum` over float columns. Each is incremental (an O(p) warm start, then O(1) a bar) and `[@zero_alloc]`. |
| [`Indicator`](indicator.mli) | SMA, EMA, Bollinger, RSI (Wilder), MACD and daily VWAP, with TradingView's definitions, plus `Custom` studies built from kernels. Each output is a bar-indexed `Series`, recomputed from the first bar that changed. |

## Scope

Most named indicators are variations on a few cores:
- weighted averages
- smoothed change
- centre ± dispersion
- rolling extremes
- smoothed true range
- volume- or sign-weighted sums

`Kernel` ships those cores, and `Indicator.Custom` turns a few kernel
calls into a study with everything the built-ins get: incremental ticks,
history in front, panes, legends and autoscaling. ATR, for example:

```ocaml
let atr p = Indicator.Custom {
  name = "ATR " ^ string_of_int p; outputs = [| ("ATR", Indicator.Line) |];
  hidden = 1; overlay = false; range = None; levels = [||]; warmup = p;
  compute = (fun b ~outs ~hidden ~from ~n ->
    Kernel.true_range ~high:(Bars.unsafe_high b) ~low:(Bars.unsafe_low b)
      ~close:(Bars.unsafe_close b) ~dst:hidden.(0) ~from ~n;
    Kernel.rma ~src:hidden.(0) ~dst:outs.(0) ~first:0 ~p ~from ~n) }
```

The tests build ATR, Stochastic %K, WMA and OBV this way and check them
against from-scratch definitions. New named indicators aren't planned:
the six built-ins stay for TradingView compatibility. See
[scope](../../docs/scope.md).

## OxCaml here

- Every kernel, `recompute` and `advance` are `[@zero_alloc]`; helpers return `float#` so nothing is boxed. A live tick costs one step per output.
- `stdev` slides Welford's update (mean and M2) instead of re-summing the window, which made Bollinger bands 1.8× faster over 1M bars (52 → 29 ms, native).
- A custom study's `compute` is user code, so it's called through one `[@zero_alloc assume]` function kept out of line: the built-in path stays checked. `Indicator.t` is `value mod non_float` rather than `mutable_data` because a custom spec holds a function.

## Interview topics it exercises

Streaming and online algorithms (rolling windows, exponential smoothing, Wilder's RSI, sliding variance, rolling extremes in amortised O(1)); incremental recomputation after edits and backfills.
