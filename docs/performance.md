[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# How fast the charts are

A million candles took **121–145 milliseconds to load** on an M4 Pro. The chart kept
up with a 120 Hz screen, drawing **120 frames a second** while prices changed and while
we dragged the whole million across the screen. With 100,000 candles it loaded in
27 ms and stayed at 120 frames a second.

These are results from one Chromium browser on one machine. Loading starts when the
data is already on the page. It doesn’t include downloading prices.

<a id="against-lightweight-charts-candles"></a>

## Against Lightweight Charts

With up to 10,000 candles both charts stayed smooth. The biggest differences came
with long histories, when a new trade arrived or every bar was on screen.

The table gives frames per second (fps) except for the last two rows. Pan means drag
the chart. A live tick is a new trade. Here p99 means 99% of frames finished within
the time shown. LWC means TradingView’s Lightweight Charts. Each candle shows one
price bar. Both charts also show coloured bars for volume, the amount traded.

| Phase | tradecaml 0.3.0, 1M candles | LWC 5.2.1, 1M | LWC, 100k | LWC, 10k |
|---|---|---|---|---|
| Pan, last 150 bars | 120 fps | 119–120 | 120 | 120 |
| Pan, 2,000 bars | 120 | 119 | 120 | 120 |
| Zoom between 20,000 and 280 bars | 120, no slow frames | 116–117, 11–16 slow frames (p99 16.7 ms) | 119 | 120 |
| Crosshair sweep, 2,000 bars | 120 | 120 | 120 | 120 |
| Live tick (new bar every 10 frames) | 120 | **2–3** (about 380 ms a frame) | **29** | 120 |
| Live tick, crosshair shown | 120 | **2** | **27** | 120 |
| Pan, all bars in view | 120 | **2** (about 500 ms a frame) | **28** | 120 |
| Load (data in to chart built) | 121–145 ms | 917–1,027 ms | 168 ms | 12 ms |
| JavaScript memory after the run | 148–166 MB | 0.9–2.3 GB | 435 MB | 20 MB |

The display can’t show more than 120 fps. At 100,000 candles tradecaml used 26 MB of
JavaScript memory. [How to repeat the comparison](#repeat-the-browser-tests).

## How it stays fast

### Draw only what fits

The chart finds the part you can see by halving the search area at each step. After
that, most of the work depends on the width of your screen.

For a line with more than two points per pixel across, the chart keeps the first,
lowest, highest and last point in each group. This method is called M4. You still see
the peaks and dips. A peak or dip near an edge can move one pixel sideways.

When candles would be narrower than 2.5 CSS pixels, or three pixels on an ordinary screen,
the chart combines 2, 4, 8 or more bars at a time. It keeps the first price, highest high,
lowest low and final price and adds up the volume. There are usually only about 150 to 450
candles to draw. That took less time than drawing a line in these tests.

### Reuse work as you move

Groups stay attached to the data. Dragging doesn’t change which bars belong together.

| What changes | What the chart works out again |
|---|---|
| You drag | Just the groups coming into view |
| You zoom out | Keeps the same groups until the data in each pixel passes the next power of two. Then it joins pairs of the smaller groups it still has |
| You zoom back in | Reuses a recent width if it still has it |
| A trade comes in | One group at each candle size and one value for each indicator line |
| You edit a point | The group it belongs to and sometimes the visible groups after it. Those before the earliest recent edit stay |
| You move the pointer | Just the crosshair layer |
| Nothing changes | Nothing |

For lines it remembers four widths. Each width is a power of two in data units, chosen
as wide as possible without exceeding one pixel. One or two groups usually fall in a
pixel column. The chart combines them as it draws.

For candles it keeps each group size once built. For scales it keeps highs, lows and
volume in blocks, then summaries of pairs of blocks and so on. Finding the extremes or
changing one price takes a few steps even with a million bars. Live trades don’t
rebuild all the summaries.

### Add history without moving the chart

Each [column](../src/colstore/column.mli) holds numbers in blocks of 4,096. Adding at
either end leaves old values in place. Their summaries and candle groups stay with them.

Indicators are calculations like moving averages. They share one column of bar positions
and store their own results. When you add older bars, the chart calculates from the new start until the
results meet the old ones. A full calculation writes straight into the arrays and makes
the summaries in one pass.

Each indicator line uses the first, lowest, highest and last value per candle group.
That’s at most about 450 strokes in these tests. The summaries give the answers directly,
so there’s no extra set of groups to keep for zooming.

### Draw the parts that changed

The background and axes, prices and crosshair sit on separate layers. The chart reuses
colours and fonts until the theme or screen density changes. It remembers label widths
and formats prices again only when the scale marks change.

Candle bodies, thin lines above and below them and volume bars are rectangles aligned
to pixels. WebGPU draws copies of a rectangle, clipped to each panel. Canvas 2D fills
all shapes of one colour together.

On the graphics card each line segment uses a rectangle too. A small program smooths
the edges and rounds the ends. Where segments overlap, it keeps the stronger colour so
the join won’t darken twice. The area fill goes underneath.

### Avoid pauses to clean up memory

The OxCaml release compiler checks the main drawing calculations, live updates and
appends for new memory use. Functions marked `[@zero_alloc]` fail the build if they
break the rule. Growing buffers through [`Grow`](../src/colstore/grow.mli) and a few
other slow paths are exceptions. Search for `zero_alloc assume` to find them.
Development builds skip this check because calls between modules can look as if they
need memory.

Tests compare stored results with fresh calculations after random drags, zooms,
mouse-wheel steps, resizes, appends, trades and edits. They check line groups,
candles and each indicator.

## What took the time

The [comparison page](../bench/compare/candles.html) runs both libraries on the same
bars with the same visible ranges. Each draws on its own screen refresh. We set
`minBarSpacing: 0.0001` in Lightweight Charts so it could show all bars. Its default
settings gave the same cost for a live update.

At a million candles, a separate measurement of Lightweight Charts gave these times.

| Work | Candles alone | With volume |
|---|---:|---:|
| `update()` | 5 ms | 12 ms |
| Drawing the following frame | 230 ms | 370 ms |

Leaving a crosshair on the chart with the mouse or `setCrosshairPosition` took the
`update()` call itself to about 360 ms.

We used a visible Chromium window on an Apple M4 Pro.
It measured 1042 × 1046 CSS pixels at twice that resolution on a 120 Hz display.
tradecaml used a WebGPU release build. We alternated libraries for two rounds at one
million candles and ran one round each at 100,000 and 10,000. The final memory reading,
`performance.memory.usedJSHeapSize`, includes the page’s copy of the bars, about 50 MB
at one million for both libraries.

## Detailed timings

The next tables time calculations before the browser draws. Native means a program
compiled for the machine. Node runs the same OCaml compiled to JavaScript on V8.
We used an M4 Pro and OxCaml’s release settings. A millisecond (ms) is a thousandth of
a second. Half the frames finish within p50, 95% within p95 and 99% within p99.

### One million points on a line

Fitting the scale and choosing the points to draw on a plot 3,000 device pixels wide.
These are the middle results of three runs.

| Case | Native p50 / p99 | JS (Node) p50 / p99 |
|---|---|---|
| Panning, all 1M points in view | 0.054 / 0.069 ms | 0.076 / 0.15 ms |
| Panning, 10% in view | 0.064 / 0.075 ms | 0.089 / 0.15 ms |
| Append + set_last + update | 0.067 / 0.076 ms | 0.113 / 0.14 ms |
| Zoom sweep (5% per frame, in and out) | 0.081 / 0.33 ms | 0.145 / 0.54 ms |

An update needed no new memory. Reusing groups made dragging and live updates about
8 to 10 times faster than recalculating every column. Keeping several widths made
the middle zoom frame 4 times faster natively and 2.9 times faster in Node. In the
same session, rebuilding every column had taken 0.32 / 0.50 ms natively and
0.42 / 0.70 ms in Node (p50 / p99). Dragging stayed within about 0.01 ms. The slow
zoom frames needed a width the chart no longer had.

### One million candles

One run fitting the scale and placing candles for one-minute bars with weekends skipped.
The plot was 3,000 × 1,400 device pixels, with 20% for volume.

| Case | Native p50 / p99 | JS (Node) p50 / p99 |
|---|---|---|
| Panning, all 1M bars in view (merged ×4096) | 0.004 / 0.006 ms | 0.018 / 0.074 ms |
| Panning, last 150 bars | 0.003 / 0.004 ms | 0.014 / 0.044 ms |
| Panning, last 2000 bars (merged ×8) | 0.005 / 0.010 ms | 0.021 / 0.037 ms |
| Zoom sweep (level changes) | 0.007 / 0.016 ms | 0.034 / 0.093 ms |
| Live tick, new bar every 10 frames | 0.003 / 0.004 ms | 0.013 / 0.036 ms |

Building every group size once took 11 ms natively and 38 ms in Node. The browser does
this in spare time just after loading to avoid a pause on the first zoom out.

### Six indicators on those candles

One run with [all six indicators](chart-types.md#indicators-and-panes). BB means Bollinger bands.
The full computations are the middle results of five runs.

| | Native | JS (Node) |
|---|---|---|
| Full computation (when added or data replaced) | SMA 5, EMA 3, BB 14, VWAP 11, RSI 12, MACD 18 ms | 14, 8, 39, 26, 24, 33 ms |
| All six on a live tick, p50 / p99 | 0.001 / 0.003 ms | 0.004 / 0.048 ms |
| Their 10 lines, panning all bars, p50 / p99 | 0.08 / 0.13 ms | 0.22 / 0.37 ms |
| Their 10 lines, zoom sweep, p50 / p99 | 0.12 / 0.37 ms | 0.27 / 0.64 ms |

### Add 2,000 older bars to one million

These times include four indicators and the candle groups, except where marked.

| | Flat arrays | Chunked |
|---|---|---|
| Native | 222 ms | 3.2 ms |
| Node | ~360 ms for the copy alone | 18 ms |

### Whole frames in the browser

These times include fitting the data, axes, the layer over the chart and drawing with
Canvas 2D.

| View | Action | p50 / p95 / p99 |
|---|---|---|
| Candles at 1280 × 800 at twice the resolution | Drag | 0.3 / 0.6 / 1.0 ms |
| All one million bars with SMA, EMA, RSI and MACD | Drag | 0.6 / 0.8 / 1.5 ms |
| Same four indicators | Zoom | 0.6 / 1.0 / 1.3 ms |

## Repeat the browser tests

Build the pages, then serve them from the folder the build made.

```bash
scripts/build.sh @demo
```

```bash
python3 -m http.server 8765 --directory _build/default
```

Keep the window visible for frame rates. On `http://localhost:8765` open
`/bench/compare/candles.html?lib=tradecaml&bench=1`, then change the query to
`?lib=lwc&bench=1`. Add `&n=100000` for fewer candles. Each of the seven actions in
the comparison table runs for four seconds. Read the results in `window.compareBench`.

The following pages run five four-second tests each. They drag with everything in view,
drag with 10% in view, zoom, move the crosshair and append every frame.

| Page | What it runs |
|---|---|
| `/demo/speed.html?bench=1` | tradecaml candles on WebGPU. Add `&renderer=canvas` for Canvas 2D or `&type=line` for a line |
| `/bench/compare/index.html?lib=uplot&bench=1` | uPlot lines |
| `/bench/compare/index.html?lib=lwc&bench=1` | Lightweight Charts lines |

Each reports fps, time spent working and time between frames at p50, p95 and p99,
plus slow frames. Read `window.tradecamlBench` in the demo or `window.compareBench`
in the comparisons.

In the demo, call `tradecamlProfile(600, 'pan')` to run 600 frames back to back and
see time per layer. Try `'zoom'`, `'crosshair'` or `'engine'` too. This works in a
hidden tab or automated test. It measures processor work only, without waiting for
the graphics card.

## Repeat the calculation tests

```
scripts/build.sh @runtest      # test/test_core.ml (chart) and test/test_lob.ml (order book)
scripts/build.sh bench/bench.exe bench/js/bench.bc.js bench/lob_bench.exe
./_build/default/bench/bench.exe 1000000          # native
./_build/default/bench/lob_bench.exe 4000000        # matching engine, see src/lob/README.md
node _build/default/bench/js/bench.bc.js 1000000  # same code via js_of_ocaml on V8
```

## Keep the JavaScript file small

`scripts/bundle.sh` checks the finished file. It fails above 80 KiB with gzip or if
either of these adds extra code.

| What adds size | What to use in code that goes into the file |
|---|---|
| `Printf` and `Format`. `Printf` adds about 40 KB before compression | `Text.fixed`, `Text.number` and string concatenation. `Jsx` calls JavaScript directly because `Js_of_ocaml`’s error printers bring in `Printf` |
| General comparisons such as `Stdlib.max`, `min`, `compare` or `=` on variants. One `max` added 14 KB through `caml_compare` | `Int.max`, `Float.min`, `String.equal` or `match` |

## The other libraries

Measured on an M4 Pro. To repeat one, run `scripts/bench.sh` and its name, with nothing else
running. A nanosecond (ns) is a billionth of a second and a microsecond (µs) a millionth.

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
| Moving a selection in one of six linked charts, 1M trades | 7.5 µs | `slice_bench` |
| Adding a row to a profit curve with four parts | 39 ns | `profit_bench` |
| The worst fall in any stretch of a 10M-row profit curve | 1.0 µs | `profit_bench` |
| Ladder update after one price change | 60 ns | `ui_bench` |
| Ladder update after 200 price changes | 2.4 µs | `ui_bench` |
| Preparing a frame of a line chart with all 1M points in view | 0.05 ms | `bench` |
