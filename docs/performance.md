[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# Performance

## How it stays fast

- **Viewport only.** Binary search finds the visible index range, so cost is set
  by screen width, not dataset size.
- **M4 level of detail.** When more than 2 points share a pixel column, the column
  is reduced to first/min/max/last, which looks the same as drawing every point.
- **Cached bins.** Points are binned in data space at power-of-two widths, the
  widest no wider than a pixel (one or two bins per pixel column, merged as
  they're drawn). A bin's contents depend only on its width, not on where the
  view is, and the last four widths are cached between frames:
  - panning only computes the bins scrolling into view;
  - zooming keeps its bins until the pixel width crosses a power of two, then
    builds the coarser width by merging pairs of finer bins, or finds a width
    it saw recently (zooming back) still cached;
  - appends/edits recompute only the bins they touch (`Series` keeps a ring of
    recent edit positions).

  A property test checks the cached result equals a from-scratch one after
  random pans, zooms, wheel-sized zoom steps, resizes, appends and edits.
- **Min/max pyramid.** Range extrema take O(log n), and appends or edits update
  O(log n) summaries. Live data never triggers a rebuild. Bars keep one each over
  high, low and volume for autoscaling.
- **Merged candles.** When candles would be narrower than ~2.5 CSS px, groups of
  2, 4, 8… bars become one candle (first open, highest high, lowest low, last
  close, summed volume). Groups are pinned to multiples of their size, so panning
  never reshuffles them. Each level is built from the one below and cached. A live
  tick recomputes one group per level, and a property test checks cached levels
  against a fresh build. Only ~150–450 candles are ever drawn, so a candle frame
  is cheaper than a line frame.
- **Incremental indicators.** Each output is a bar-indexed `Series`. All indexed
  series share one x column, so an output costs only its values. A live tick
  recomputes one value per output, from where the bars changed. A full
  computation writes straight into the arrays and rebuilds the min/max summaries
  in one pass. Property tests check every indicator against a from-scratch
  definition, before and after random appends, ticks and edits.
- **Indicator lines follow the candles.** On a candle chart an indicator line is
  drawn one first/min/max/last stroke per candle group, not per pixel column. That
  is ≤ ~450 strokes from O(log n) range queries, with nothing to cache, so zooming
  costs the same as panning.
- **Rectangles, not paths.** Wicks, bodies and volume bars are pixel-snapped
  rectangles from the core. WebGPU draws them as one instanced quad each, with a
  scissor per pane. Canvas 2D fills one path per colour.
- **Allocation-free frame path, checked by the compiler.** The per-frame and
  per-tick functions (`Lod.compute`, `Candles.compute`, `Profile.compute`,
  `Model.update`, indicator and style updates, `Series`/`Bars` appends) carry
  OxCaml's `[@zero_alloc]`, so a release build fails if they could allocate.
  Floats cross non-inlined calls unboxed (`float#`), `Model` returns its visible
  range as an unboxed tuple, and storage types are declared `mutable_data` so
  arrays of them aren't checked for floats. Buffer growth is the one exception:
  it goes through `Grow` (and a few slow paths marked the same way), which are
  assumed allocation-free; `grep "zero_alloc assume"` lists them all. The check
  runs in release builds only (`scripts/build.sh`): in dev builds every
  cross-module call looks like it might allocate.
- **Layered, on-demand redraw.** Background/axes, series, and crosshair are
  separate canvases. Moving the mouse redraws only the overlay. An idle chart does
  nothing.
- **No per-frame string building.** Colour/font strings are built once per
  theme/DPR, label widths are cached, and price labels are reformatted only when
  the ticks change.
- **GPU lines.** Each segment is an instanced quad shaded with an analytic capsule
  distance (round joins, exact anti-aliasing). MAX blending prevents
  double-darkening; the fill goes underneath with destination-over blending.

## Chunked storage

Every column is a directory of 4096-value chunks (`Column`), so growing never
copies. A value's physical position never changes, even when history is added in
front, and pyramids and merged candle groups are pinned to those positions. A
backfill therefore only adds entries. Indicators recompute from the new first bar
until their values match what was already there.

Backfilling 2,000 bars onto 1M, with four indicators and candle levels:

| | Flat arrays | Chunked |
|---|---|---|
| Native | 222 ms | 3.2 ms |
| Node | ~360 ms for the copy alone | 18 ms |

## Keeping it tiny

Two rules, enforced by `scripts/bundle.sh` (it fails the build if either is broken):

1. **No Printf/Format** in `src/`. Printf adds ~40 KB raw. Use `Text.fixed` /
   `Text.number` and `^`. The `Js_of_ocaml` library is not linked for the same
   reason: its exception printers pull in Printf. `Jsx` declares the runtime
   primitives directly.
2. **No polymorphic comparison** in `src/`. `Stdlib.max`/`min`/`compare` and `=`
   on variants link `caml_compare`, which drags in int64/bigarray/marshal runtime
   (+14 KB raw for a single stray `max`). Use `Int.max`, `Float.min`,
   `String.equal`, or `match`.

## Against Lightweight Charts: candles

[`bench/compare/candles.html`](../bench/compare/candles.html) runs tradecaml and TradingView's
Lightweight Charts 5.2.1 in the same page, on the same bars, through the
same scripted phases, four seconds each. Both draw candles over a coloured
volume histogram, and both render on their own animation frame, so the
measure is frames per second. Views are logical bar ranges on both. LWC
gets `minBarSpacing: 0.0001` so it can show every bar, as tradecaml does
by merging candles; with LWC's defaults, its live-tick cost is the same.

| Phase | tradecaml 0.3.0, 1M candles | LWC 5.2.1, 1M | LWC, 100k | LWC, 10k |
|---|---|---|---|---|
| Pan, last 150 bars | 120 fps | 119–120 | 120 | 120 |
| Pan, 2,000 bars | 120 | 119 | 120 | 120 |
| Zoom 20,000 ↔ 280 bars | 120, no slow frames | 116–117, 11–16 slow frames (p99 16.7 ms) | 119 | 120 |
| Crosshair sweep, 2,000 bars | 120 | 120 | 120 | 120 |
| Live tick (new bar every 10 frames) | 120 | **2–3** (about 380 ms a frame) | **29** | 120 |
| Live tick, crosshair shown | 120 | **2** | **27** | 120 |
| Pan, all bars in view | 120 | **2** (about 500 ms a frame) | **28** | 120 |
| Load (data in to chart built) | 121–145 ms | 917–1,027 ms | 168 ms | 12 ms |
| JS heap after the run | 148–166 MB | 0.9–2.3 GB | 435 MB | 20 MB |

tradecaml holds 120 fps in every phase at 1M and at 100k candles (where it
loads in 27 ms with a 26 MB heap). 120 is the display's rate, so that's a
ceiling, not its cost: the engine tables above give that.

**Where the gap is.** At a few thousand to 10k candles both libraries hit
120 fps throughout. The gap opens with deep history. Lightweight Charts'
cost per live update grows with the series: measured on its own, at 1M
candles an `update()` costs 5 ms (12 ms with a volume series) and the frame
after it 230 ms (370 ms with volume), with its default options too. A crosshair left on the chart
(a trader's mouse over it, or `setCrosshairPosition`) makes the `update()`
call itself about 360 ms. tradecaml's live tick recomputes one merged
group per level and one value per indicator, so it doesn't grow with
history.

**Setup:** Apple M4 Pro, the Claude desktop app's browser pane (Chromium),
1042 × 1046 CSS px at 2×, 120 Hz, the pane in view. tradecaml is the
release build on WebGPU. There were two alternating rounds at 1M candles
and one at 100k and 10k. Heap is `performance.memory.usedJSHeapSize` at the
end, and includes the page's own copy of the bars (about 50 MB at 1M for
both).

```bash
scripts/build.sh @demo
```

```bash
python3 -m http.server 8765 --directory _build/default
```

Open `/bench/compare/candles.html?lib=tradecaml&bench=1`, then `?lib=lwc&bench=1`
(add `&n=100000` for fewer candles). Results are left in
`window.compareBench`.

## Tests and benchmarks

```
scripts/build.sh @runtest      # test/test_core.ml (chart) and test/test_lob.ml (order book)
scripts/build.sh bench/bench.exe bench/js/bench.bc.js bench/lob_bench.exe
./_build/default/bench/bench.exe 1000000          # native
./_build/default/bench/lob_bench.exe 4000000        # matching engine, see src/lob/README.md
node _build/default/bench/js/bench.bc.js 1000000  # same code via js_of_ocaml on V8
```

Engine per frame (autoscale + LOD), 1M points, 3000-device-px plot, M4 Pro,
median of three runs:

| Case | Native p50 / p99 | JS (Node) p50 / p99 |
|---|---|---|
| Panning, all 1M points in view | 0.054 / 0.069 ms | 0.076 / 0.15 ms |
| Panning, 10% in view | 0.064 / 0.075 ms | 0.089 / 0.15 ms |
| Append + set_last + update | 0.067 / 0.076 ms | 0.113 / 0.14 ms |
| Zoom sweep (5% per frame, in and out) | 0.081 / 0.33 ms | 0.145 / 0.54 ms |

Measured on OxCaml with the release profile; an update allocates nothing.
Caching bins made panning and live updates ~8–10× faster than recomputing
every column. Caching them per power-of-two width made the zoom sweep 4×
faster natively and 2.9× in Node at p50 (from 0.32 / 0.50 ms and
0.42 / 0.70 ms in the same session, when every zoom frame rebuilt every
column), with panning within ~0.01 ms of before. The p99 frames are the ones
that zoom in to a width that's no longer cached.

Candles per frame (autoscale + geometry), 1M one-minute bars with weekends
skipped, 3000 × 1400 device-px plot with a 20% volume pane, single run:

| Case | Native p50 / p99 | JS (Node) p50 / p99 |
|---|---|---|
| Panning, all 1M bars in view (merged ×4096) | 0.004 / 0.006 ms | 0.018 / 0.074 ms |
| Panning, last 150 bars | 0.003 / 0.004 ms | 0.014 / 0.044 ms |
| Panning, last 2000 bars (merged ×8) | 0.005 / 0.010 ms | 0.021 / 0.037 ms |
| Zoom sweep (level changes) | 0.007 / 0.016 ms | 0.034 / 0.093 ms |
| Live tick, new bar every 10 frames | 0.003 / 0.004 ms | 0.013 / 0.036 ms |

Indicators over the same 1M bars, single run:

| | Native | JS (Node) |
|---|---|---|
| Full computation (when added or data replaced) | SMA 8, EMA 7, BB 35, VWAP 14, RSI 19, MACD 27 ms | 19, 15, 68, 23, 48, 57 ms |
| All six on a live tick, p50 / p99 | 0.001 / 0.003 ms | 0.004 / 0.048 ms |
| Their 10 lines, panning all bars, p50 / p99 | 0.08 / 0.13 ms | 0.22 / 0.37 ms |
| Their 10 lines, zoom sweep, p50 / p99 | 0.12 / 0.37 ms | 0.27 / 0.64 ms |

In the browser with SMA, EMA, RSI and MACD over 1M bars (Canvas 2D, all bars
in view), a whole frame takes 0.6 / 0.8 / 1.5 ms p50/p95/p99 panning and
0.6 / 1.0 / 1.3 ms zooming.

Building every merged level for 1M bars costs 11 ms natively and 38 ms in Node,
once. The chart does it in an idle callback right after loading, so the first
zoom-out doesn't stutter. In the browser at 1280 × 800 @2×, a full candle pan
frame (geometry, axes, overlay and Canvas 2D drawing) is 0.3 / 0.6 / 1.0 ms
p50/p95/p99.

In the page, `tradecamlProfile(600, 'pan' | 'zoom' | 'crosshair' | 'engine')` runs
frames synchronously and returns a per-layer breakdown. It works in hidden tabs
and in CI, but measures CPU work only.

Real frame rates need a visible window on the 120 Hz display. Open each page
and it runs itself:

- `demo/index.html?bench=1` (tradecaml candles, WebGPU), `...&renderer=canvas`, and
  `...&type=line` for the line chart
- `bench/compare/index.html?lib=uplot&bench=1`
- `bench/compare/index.html?lib=lwc&bench=1`
- `bench/compare/candles.html?lib=tradecaml&bench=1` and `?lib=lwc&bench=1` (candles, see above)

Each runs five 4 s phases (pan with everything in view, pan with 10% in view,
zoom, crosshair sweep, live append every frame). Each phase reports FPS,
p50/p95/p99 work, frame interval, and slow frames. Results are also left in
`window.tradecamlBench` / `window.compareBench`.

## The other libraries

Measured on an M4 Pro. To repeat one, run `scripts/bench.sh` and its name, with nothing else
running.

| | Time | Name |
|---|---|---|
| Matching engine, one operation with 100,000 resting orders | 58 ns | `lob_bench` |
| Decoding a Nasdaq message, and keeping the book for all 8,906 stocks | 63 ns | `itch_bench` |
| Checking a FIX execution report and reading six fields | 0.75 µs | `bench_fix` |
| Getting a number to another core, half of there and back | 83 ns | `bench_handoff` |
| Recording a market event with fills and displayed sizes | 148 ns | `hindsight_bench` |
| Colouring a 1,400 × 200 map over 1M events | 8.2 ms | `fill_map_bench` |
| Trying 540 strategies on SPY's morning, 1.35M events, 12 cores | 4.3 s | [`sweep`](../examples/sweep.ml) |
| Matching a trade to the latest quote, joining two sorted columns | 2.9 ns | `micro_bench` |
| Moving a selection in one of six linked charts, 1M trades | 6 µs | `slice_bench` |
| Ladder update after one price change | 59 ns | `ui_bench` |
| Ladder update after 200 price changes | 2.5 µs | `ui_bench` |
| Preparing a frame of a line chart with all 1M points in view | 0.05 ms | `bench` |
