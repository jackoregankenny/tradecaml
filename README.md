# tradecaml

A fast time-series chart in OCaml, aiming to be an open TradingView
alternative. It draws candlesticks over a volume pane, with indicators over
the price or in panes of their own, or a line. It stays at 120 FPS with a
million or more bars or points, live updates included.

The library ships as **152 KB raw / 59 KB gzip / 52 KB brotli** (uPlot is ~21 KB
gzip and draws lines only; Lightweight Charts is ~45 KB without indicators).

## Layout

| Path | What |
|---|---|
| `src/colstore` (`tradecaml.colstore`) | Columnar storage: `Column` (chunked floats), `Series` (x/y line data), `Pyramid` (O(log n) range extrema), `Grow` (buffer growth for `[@zero_alloc]` code), `Float_u` |
| `src/scale` (`tradecaml.scale`) | `View` (viewport), `Ticks` (numeric, log, calendar and bar-index ticks, UTC), `Text` (formatting without Printf) |
| `src/downsample` (`tradecaml.downsample`) | `Lod`: M4 line reduction with per-width bin caching, and lines in step with merged candles |
| `src/market` (`tradecaml.market`) | `Bars` (columnar OHLCV), `Interval` (1m…W, alignment, resampling), `Book` (order-book depth over time), `Footprint` (bid/ask volume per price per bar), `Gen` (synthetic data) |
| `src/ta` (`tradecaml.ta`) | `Indicator`: SMA, EMA, Bollinger, RSI, MACD, VWAP, incremental |
| `src/engine` (`tradecaml.engine`) | The chart engine: `Model` (autoscale, pan/zoom, live follow), `Candles`, `Histogram`, `Profile`, `Sessions` (SVP, TPO), `Style` (bar styles, Heikin-Ashi), `Drawing`, `Feed`, `Theme`, `Stats` |
| `src/tradecaml` (`tradecaml`) | All of the above under one name (`Tradecaml.Bars`, …). Each library depends only on those above it, and every module has an `.mli`. |
| `src/web` (`tradecaml.web`) | js_of_ocaml: `Chart` (public widget), `Jsx` (FFI on runtime primitives). `Gpu` and `C2d` are private. |
| `src/js` | JS entry point, built into `dist/tradecaml.js` |
| `demo/` | Demo page with HUD, scripted benchmark and `window.tradecamlProfile` |
| `bench/` | Native engine benchmark, the same code compiled to JS (`bench/js`), and `compare/` against uPlot 1.6.31 and Lightweight Charts 4.2.3 |
| `test/` | Property tests (qcheck) |
| `bonsai/` | Optional Bonsai v0.18 component (`tradecaml.bonsai`) and example app. See [bonsai/README.md](bonsai/README.md) |

## Using it

OCaml (js_of_ocaml):

```ocaml
let chart = Chart.create_candles ~parent ~name:"ZC1! · 1m" (Bars.of_arrays ~time ~open_ ~high ~low ~close ~volume) in
Chart.tick chart ~price ~volume                                   (* a trade in the forming bar *)
Chart.append_bar chart ~time ~open_ ~high ~low ~close ~volume     (* the next bar *)
let rsi = Chart.add_indicator chart (Rsi 14) in                   (* a pane of its own *)
ignore (Chart.add_indicator chart (Ema 50));                      (* over the price *)
Chart.remove_indicator chart rsi

let chart = Chart.create ~parent ~theme:Theme.dark (Series.of_arrays xs ys) in
Chart.append chart x y   (* the view follows the latest point *)
```

Candles sit on a bar-index axis, as on TradingView: bar `i` is drawn at x = `i`,
so nights, weekends and holidays take no space, and times only label the axis.
Labels still fall on calendar boundaries (a day tick after a weekend reads
Monday's date). The chart opens on the last 150 bars (`?visible_bars`).
Double-click or Home returns there. Fit shows everything.

**Indicators and panes.** SMA, EMA, Bollinger bands and VWAP draw over the
price, and the price scale stretches to keep them in view. RSI and MACD each
get a pane under the volume. Panes share the time axis and crosshair. Each has
its own autoscaled y axis (RSI is fixed at 0–100 with a shaded 30–70 band) and
legend, and you drag the line between two panes to resize them. Definitions
follow TradingView's defaults:
- EMAs are seeded with an SMA.
- RSI uses Wilder smoothing.
- Bollinger bands use the population standard deviation.
- VWAP restarts every UTC day.

Indicators are for candle charts only.

**Price scales.** The four TradingView modes:
- **Regular.**
- **Logarithmic:** equal percentage moves take equal height.
- **Percent:** change since the first visible bar, re-based as you pan.
- **Indexed to 100:** the same, with that bar at 100.

Toggle them with the `%`, `log` and `A` (autoscale) buttons in the corner under
the price axis, or call `Chart.set_scale` / `chart.setScale("log")`.
- Only log changes the geometry. Prices are mapped through `ln` as candles,
  lines and overlays are drawn. The cached M4 columns hold raw values, so switching
  modes keeps the cache.
- Percent and indexed relabel a linear axis.
- Property tests check that every drawing path gives the same rectangles and
  points in log mode as it does for log-transformed data on a linear scale.

**Bar styles.** Candles, hollow candles, volume candles, Heikin Ashi, bars
(OHLC), high-low, columns, line, line with markers, step line, area, HLC area,
baseline, session volume profile, TPO, footprint, a liquidity heatmap, Renko, line break, Kagi
and point & figure, as in TradingView's style menu (`Chart.set_chart_style`,
JS `setStyle("heikin-ashi")`).
- **Hollow candles** are coloured against the previous close and hollow when
  close > open.
- **Bars** have open and close ticks.
- **Heikin-Ashi** draws candles of derived bars. They're kept in step
  incrementally (a tick recomputes one bar) and checked against the definition
  after random appends, ticks, edits and prepends.
- **Volume candles** are as wide as their volume, from 20% of the slot for the
  quietest bar in view to all of it for the busiest.
- **High-low** draws a body over each bar's range. **Columns** run from the
  close down to the pane's bottom, coloured against the previous close.
- **HLC area** fills from high to close (up colour) and close to low (down
  colour), slot-wide so neighbours join, under the close line.
- **Step line** holds each close until the next bar. **Line with markers** adds a
  dot per bar once bars are wide enough to tell apart.
- **Line, area and baseline** draw the closes with the candle-grouped line LOD,
  and autoscale to the closes. Baseline splits at the middle of the price pane,
  each side filled towards the base.

**Footprint** (`setStyle("footprint")`) is an order-flow chart. Each bar is
split into price rows, and each row shows the bid volume (sells hitting the bid)
on the left and the ask volume (buys lifting the ask) on the right. A thin
candle sits beside the rows.
- **Cells:** each cell is tinted by its delta (ask − bid), relative to the
  bar's largest delta. The busiest row (the bar's POC) is outlined, and the
  bar's delta is printed underneath.
- **Imbalances:** diagonal imbalances are bold. A buy imbalance is ask volume
  at least 3× the bid one row below it; a sell imbalance is bid volume at least
  3× the ask one row above.
- **Rows:** rows merge 1, 2, 5, 10… ticks so they stay at least 15 px tall.
  The tick is a nice step of about a fourteenth of the recent bars' range.
  Below 52 px per bar the chart falls back to candles.
- **Data:** history is synthesised from each bar's OHLC (`Footprint`). Price
  walks open, low, high, close (or open, high, low, close for a falling bar)
  through every row, and up-moves lift the ask while down-moves hit the bid. It
  is deterministic per bar.
- **Live trades:** live trades are recorded for real. Each frame, the growth
  of the last bar's volume goes to its close, classified by the tick rule.
  Recorded bars are kept by physical position, so loading history in front
  leaves them alone.
- **Allocation:** `Footprint.fill` (synthesis and row merging) is checked
  `[@zero_alloc]`. The cells and text are drawn with Canvas 2D on the
  background canvas, so they look the same on both backends.

**Price-only charts**: Renko, line break, Kagi and point & figure
(`setStyle("renko")`, `"line-break"`, `"kagi"`, `"point-figure"`). Each turns
the closes into its own bars, called bricks (`Bricks`), formed by price moves
rather than time. The bricks replace the bars on the x axis, so indicators,
volume, autoscale and drawings all work on bricks, as on TradingView.
- **Renko:** a brick per box of movement, with two boxes to reverse.
- **Line break:** three lines. A new line starts when the close passes the
  last line's end; a reversal needs the close to pass the extreme of the last
  three lines.
- **Kagi:** the line extends with the price and turns when the price comes
  back by the reversal amount. It's drawn thick in the up colour (yang) from
  where it rises above the previous shoulder, and thin in the down colour
  (yin) from where it falls below the previous waist.
- **Point & figure:** columns of X and O boxes, with three boxes to reverse.
  Each column becomes a solid bar when the boxes are too small to draw.
- **Box size:** a nice step of the average true range over 50 bars. It's the
  ATR for Renko, half of it for P&F, and twice it for the Kagi reversal.
  `Bricks.create ~box` fixes it instead.
- **Live updates:** the chart keeps two models: the source, which the feed
  and API change, and the bricks it draws. Renko, Kagi and P&F take the
  forming bar's price on every frame, as a tick stream would, so bricks form
  live and are never taken back. Line break waits for bars to close.
- **History:** scrolling near the first brick fetches older history.
  History in front rebuilds the bricks and keeps the view the same distance
  from the end.
- **Tests:** property tests check each chart's rules. They also check that
  building bar by bar gives the same bricks as one pass.

**Liquidity heatmap** (`setStyle("heatmap")`) shows the order book over time,
Bookmap-style. Each bar gets a column holding the resting size at every price
tick. Big resting orders show as glowing horizontal bands that end where they
were pulled or traded through. The price runs over it as a white line, large
prints show as bubbles (green buys, red sells), and the book right now is drawn
as bars against the price axis.
- **Synthetic depth:** depth is synthesised from the bar path until there's a
  level-2 feed (`Book`). It has a background book thinning away from the price
  with slowly drifting texture, plus walls: large orders, often at round
  prices, that sit for tens to hundreds of bars, get pulled now and then, and
  fade fast once price trades through them. It's deterministic per seed.
- **Following the bars:** an appended bar costs one column and a live tick
  redoes the last one (0.03 ms natively). History loaded in front generates
  only its own columns (41 ms natively for 2,000 bars onto 20,000, about 50 ms
  per page in the browser), because storage grows at either end and only the
  merged group straddling the old first bar is redone. The price grid keeps 75%
  room either side, so older history usually fits. When it doesn't, or past
  50,000 bars, everything is rebuilt (about 1 s natively for 50,000 bars).
- **Storage:** each column is one byte per price tick on a log scale, stored in
  chunks. Columns are merged (maximum per price) into levels of 2^k bars, pinned
  to the bars' positions like the candles' levels, so any zoom draws at most one
  column per candle.
- **WebGPU:** columns live in a ring of 2,048 rows in an `r8unorm` texture.
  Panning uploads only the columns that scroll in, and a live tick re-uploads
  one. A single quad's fragment shader finds each pixel's bar and price tick,
  reads the size and maps it through a six-stop ramp from the theme
  (`Theme.heat`). Trade bubbles are anti-aliased discs from their own shader.
- **Canvas 2D:** the visible columns and rows become a small image, one pixel
  each, scaled over the plot.
- **Cost:** in the browser, panning and zooming cost 0.2 ms of main-thread
  work per frame at p50 (under 0.5 ms at p99) on WebGPU, and 0.6 ms on Canvas 2D.
- **Tests:** following bars by appends and ticks gives byte-identical depth to
  one rebuild, history in front leaves old columns untouched, and merged levels
  equal the maximum of their bars.

**Session volume profile and TPO** (`setStyle("svp")`, `setStyle("tpo")`) draw a profile
inside every session: UTC days for intraday bars, Monday weeks for bars of a few
hours to a day, and four-week blocks above that.
- **SVP** draws candles over a soft volume profile per session, half the session
  wide. Rows are shaded along the theme's gradient, rising volume cool and
  falling volume warm, brighter the busier the row.
- **TPO** replaces the candles. Each 30-minute period (a day of a week, a week of
  a block) adds a block to every price row its range touched, stacked left to
  right and coloured from the session's first period to its last
  (blue → violet → pink), so you can read the session's path. Zoomed out until
  sessions are too narrow for blocks, it shows candles.
- Both mark each session's POC and draw its value area stronger, with a faint
  separator between sessions. A session that starts off-screen keeps its
  profile in view against the plot's edge.
- Finished sessions' volume profiles are cached, so only the forming one is
  rebuilt per frame. TPO comes from each period's high and low, which the bars'
  min/max summaries give directly. With 1M one-minute bars, a frame costs
  0.01 ms (SVP) and 0.2–0.3 ms (TPO) at p50, natively, with ~2 words allocated.
- Tests check sessions against UTC days, SVP rows against a naive histogram, and
  TPO counts against a naive per-period count.
- Colours come from a three-stop gradient in the theme (`Theme.ramp`), which the
  GPU shader interpolates. Canvas 2D uses 32 precomputed steps.

**Volume profile.** The visible-range volume profile shows volume at each price
over the bars in view, growing left from the price axis (`Chart.set_volume_profile`,
JS `setVolumeProfile(true)`, demo: Indicators menu or `?ind=vp`).
- Each bar's volume is spread evenly over its low–high range. Rising and
  falling bars' volume sit side by side.
- The 70% value area around the busiest row is drawn stronger, and a hairline
  marks the busiest price (the point of control) across the plot.
- Rows are about 5 CSS px. Their height is a 1-2-5 price step, so they stay put
  while you pan.
- The histogram follows the view: panning adds and removes only the bars that
  scroll in or out, and a live tick costs one bar.
- Natively, 1M bars in view cost 0.24 ms per pan frame (p50) and 0.6 ms per
  zoom frame. In the browser, p99 is 0.8 ms panning and 1.7 ms zooming.
- It's checked against a from-scratch histogram after random pans, zooms, ticks,
  appends and backfills, and the value area is checked to hold the POC and at
  least 70% of the volume.
- **Shared by every style:** volume, indicators, drawings, price scales and
  feeds. The candle frame path still allocates nothing.

**Data feeds.** A candle chart can take its bars from a feed, by symbol and
interval (1m 5m 15m 30m 1H 4H D W), much like a TradingView datafeed.
- **What a feed does:** it answers two callbacks. `history` returns the `count`
  bars before a time (`Infinity` for the latest); fewer than `count` means there
  is no more. `subscribe` delivers live trades and returns its unsubscribe
  function.
- **The session** (`Feed.session`, headless and tested):
  - loads the latest 2,000 bars;
  - pages in older history whenever the view comes within a screen of the left
    edge, keeping the same bars on screen;
  - drops answers that arrive after you've switched symbol or interval;
  - folds live trades into the forming bar.
- **What carries over when history is added:** indicators recompute and candle
  caches rebuild. Drawings stay put because they are anchored in time.
- **Synthetic feed:** `Feed.synthetic` (JS `tradecaml.syntheticFeed()`) is a
  deterministic feed with fictional agrichem symbols for demos and tests. It is
  not market data.

```js
const chart = tradecaml.candleChart(el, {
  datafeed: {
    history(symbol, interval, before, count, done) { fetchBars(...).then(done) },  // done({time, open, high, low, close, volume})
    subscribe(symbol, interval, onTrade) { const ws = ...; return () => ws.close() },  // onTrade(time, price, volume)
  },
  symbol: "UREA", interval: "15m" });
chart.setSymbol("DAP"); chart.setInterval("1H"); chart.onFeedEvent(e => ...);  // loading, loaded, prepended, live
```

**Drawing tools.** Trend line, ray, horizontal and vertical line, rectangle and
Fibonacci retracement (0 to 1, with labelled levels).
- **Placing:** arm a tool, then click once (horizontal/vertical) or twice on the
  price pane. The tool disarms after one drawing.
- **Editing:** click a drawing to select it, drag a handle to move one anchor, or
  drag the body to move it whole bars at a time. Delete removes it and Escape
  cancels.
- **Magnet:** snaps prices to the bar's open, high, low or close.
- **Anchors** are (time, price), as on TradingView. A drawing stays on its bars
  when history is loaded on the left, and can extend past the last bar.
- **Saving:** drawings serialise to a line-per-drawing text format
  (`Drawing.to_string` / `of_string`, JS `getDrawings` / `setDrawings`). The demo
  keeps them in localStorage.
- **Where the code lives:** geometry, hit-testing, snapping and serialisation are
  in core with property tests; the chart only routes input and paints. The
  library has no toolbar of its own: the demo's left strip is plain HTML calling
  `Chart.set_tool` (JS `setTool`).

```ocaml
Chart.set_tool chart (Some Drawing.Fib);
Chart.set_on_drawings_change chart (fun () -> save (Drawing.to_string (Chart.drawings chart)))
```

JavaScript:

```html
<script src="tradecaml.js"></script>
<script>
  const candles = tradecaml.candleChart(el, { time, open, high, low, close, volume, name: "ZC1!" });
  candles.tick(price, volume); candles.appendBar(time, open, high, low, close, volume);
  candles.setData({ time, open, high, low, close, volume }); candles.reset(); candles.fit();
  const id = candles.addIndicator("macd", { fast: 12, slow: 26, signal: 9 });  // sma ema bb rsi macd vwap
  candles.removeIndicator(id);

  const chart = tradecaml.lineChart(el, { x, y, theme: "dark", renderer: "webgpu", name: "BTC" });
  chart.append(x, y); chart.setLast(y); chart.setData(x, y); chart.fit(); chart.setTheme("light");
</script>
```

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

### Chunked storage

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

## Build and run

The toolchain is [OxCaml](https://oxcaml.org), Jane Street's OCaml 5.2 branch.
It lives in a project-local switch under `.oxcaml/`, and the scripts select it
themselves. One-time setup:

```
cd .oxcaml
ac_cv_func_pipe2=no opam switch create . --packages=ocaml-variants.5.2.0+ox \
  --repos ox=git+https://github.com/oxcaml/opam-repository.git,default
eval $(opam env --switch=. --set-switch)
opam pin add -y --kind=path ppx_css vendor/ppx_css     # see "ppx_css" below
brew install gmp pkgconf libffi openssl@3 zlib         # Bonsai depexts
OPAMJOBS=4 OPAMSOLVERTIMEOUT=900 taskpolicy -b opam install dune js_of_ocaml \
  js_of_ocaml-compiler js_of_ocaml-ppx qcheck-core bonsai_web
cd ..
```

Then:

```
scripts/build.sh @demo                                    # cool build (see below)
python3 -m http.server 8765 --directory _build/default   # demo at /demo/index.html
scripts/bundle.sh                                         # dist/tradecaml.js + size guard
```

Demo URL params: `n`, `renderer=webgpu|canvas`, `theme=dark|light`, `bench=1`.

**Cool builds.** `scripts/build.sh`, `scripts/bundle.sh` and `bonsai/build.sh` run
dune with `taskpolicy -b` (macOS background priority, efficiency cores only) and
2 jobs, so builds are slower but the laptop stays cool. `JOBS=N` overrides the
job count. For opam installs, use `OPAMJOBS=1 taskpolicy -b opam install ...`.

**pipe2.** On a Mac whose Xcode SDK is newer than the running macOS (here SDK 27,
macOS 26.6), OCaml's configure enables `pipe2`. The OS doesn't have it, so the
weak symbol is null, and dune (parallel builds), ocamlbuild and topkg segfault.
Build the compiler with `ac_cv_func_pipe2=no` (as above). For an existing switch,
run `ac_cv_func_pipe2=no opam reinstall ocaml-variants` (`ocaml-compiler` on
upstream OCaml switches). Check with
`grep PIPE2 $(ocamlfind ocamlc -where)/caml/s.h`, which should print `#undef`.

**ppx_css.** `bonsai_web` v0.18~preview.130.106 fails to build under dune 3.24.
Its `css_inliner` derives module names from its argument, which dune now passes
as `./name.css`, so it emits `include ./name__generated`.
`.oxcaml/vendor/ppx_css` is the same release with one change: `Filename.basename`
at that spot.

## Tests and benchmarks

```
scripts/build.sh ./test/test_core.exe && ./_build/default/test/test_core.exe
scripts/build.sh bench/bench.exe bench/js/bench.bc.js
./_build/default/bench/bench.exe 1000000          # native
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

Each runs five 4 s phases (pan with everything in view, pan with 10% in view,
zoom, crosshair sweep, live append every frame). Each phase reports FPS,
p50/p95/p99 work, frame interval, and slow frames. Results are also left in
`window.tradecamlBench` / `window.compareBench`.

## Known gaps

- The Bonsai component takes lines or bars and a bar style. Indicators, drawings
  and feeds aren't exposed there yet.
- Adding an indicator computes it over all the bars in one go: up to ~70 ms per
  indicator for 1M bars in the browser, a visible hitch. It could be spread over
  idle time.
- Indicator settings are fixed at creation; to change a period, remove the
  indicator and add it again. There's no settings UI or drawing tools yet.
- Pane sizes aren't saved, and panes can't be reordered or moved to another pane.
- Recursive indicators (EMA, RSI, MACD) keep old values once they're within
  1e-10 of what a recompute from the new first bar gives, so after a backfill
  they can differ from a full recompute by about that much.
- Feeds have no symbol search UI, no error or retry handling, and no
  exchange-session awareness: a feed's times are taken as they come.
- The baseline level sits at 50% of the pane and can't be dragged yet. Line
  styles have no crosshair dot on the close.
- Drawings have one style: no colours, widths, text or alerts yet. There is no
  undo. Channels, pitchforks, text and measuring tools are still to come. Drawings
  live on the price pane only.
- Indicator panes always autoscale on a regular scale (no log or percent there),
  and indexed-to-100 has no corner button (API only).
- Merged candle levels add ~45 MB per million bars, on top of the bars' own ~58 MB.
- The uPlot / Lightweight Charts comparison covers lines only. A candle comparison
  against Lightweight Charts is still to write.
- No exchange calendars. The bar axis closes whatever gaps the bar times have,
  but there's no session shading or holiday knowledge.
- UTC only. No time zone support yet.
- Growing to 10M bars still has occasional slow appends (worst seen 17 ms natively,
  81 ms in Node, down from 172 ms natively), from allocating chunks and the GC
  rather than from copying.
- Chunked reads add one indirection. Ten indicator lines panning over 1M bars take
  about 0.28 ms (p50), against 0.18 ms measured on flat arrays in an earlier run.
  Zooming no longer pays for it: scanning a chunk at a time, galloping to bin
  edges and reading aligned groups straight from the pyramid took a line-chart
  zoom sweep from 1.76 to 1.01 ms and ten lines from 0.44 to 0.29 ms.
- The volume profile spreads each bar's volume over its range. TradingView can
  use lower-timeframe bars instead, which is more accurate on wide bars. The first
  profile over 1M bars takes ~100 ms natively, and zooming in past its fine
  grid rebuilds it. There are no fixed-range or anchored profiles yet.
- TPO draws coloured blocks, not TradingView's letters, and has no initial
  balance, single prints or split view yet. Sessions are UTC-based (no exchange
  hours).
- Price-only charts build from closes only: Renko has no wicks, and P&F uses no
  high/low method. Box sizes can't be set from the UI yet. History in front
  rebuilds all bricks (O(n)).
- Footprint history is synthetic: bars carry no trades, and there's no trade
  feed interface for history yet, so only live trades are real. Rows from
  more than one live trade per frame are merged into one at the close.
- The heatmap's depth is synthetic: there's no level-2 feed interface yet, and
  columns are per bar (Bookmap has sub-second columns). Only the last 50,000 bars
  get depth, a backfill that leaves the price grid rebuilds all of it, and on
  Canvas 2D a log scale stretches the image linearly.
- Zooming rebuilds every column. A coarser zoom level could be built by merging
  cached columns when the width ratio is an integer.
- No GPU timestamp queries yet, no visual regression tests, no exports.
