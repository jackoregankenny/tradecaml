<p align="center">
  <picture>
    <source media="(prefers-color-scheme: light)" srcset="docs/img/hero-light.png">
    <img src="docs/img/hero-dark.png" alt="tradecaml: candles with SMA and EMA, volume, RSI and MACD panes" width="100%">
  </picture>
</p>

<h1 align="center">tradecaml</h1>

<p align="center">
  <b>A TradingView-class charting engine written in OxCaml.</b><br>
  21 chart types, live data, a million bars at 120 FPS, and a frame path the compiler checks is allocation-free.
</p>

<p align="center">
  <img alt="OxCaml 5.2" src="https://img.shields.io/badge/OxCaml-5.2-ec6813">
  <img alt="js_of_ocaml" src="https://img.shields.io/badge/js__of__ocaml-6.3%2Box-4a7ab0">
  <img alt="WebGPU and Canvas 2D" src="https://img.shields.io/badge/render-WebGPU%20%C2%B7%20Canvas%202D-5b5bd6">
  <img alt="73 zero_alloc functions" src="https://img.shields.io/badge/%5B%40zero__alloc%5D-73%20checked-2ea043">
  <img alt="59 property tests" src="https://img.shields.io/badge/tests-59%20properties-2ea043">
  <img alt="72 KB gzip" src="https://img.shields.io/badge/bundle-72%20KB%20gzip-8250df">
  <img alt="TradingView-compatible API" src="https://img.shields.io/badge/API-TradingView%20compatible-131722">
  <a href="LICENSE"><img alt="MIT licence" src="https://img.shields.io/badge/licence-MIT-blue"></a>
</p>

<p align="center">
  <a href="#drop-in-for-tradingview">Drop-in for TradingView</a> ·
  <a href="#gallery">Gallery</a> ·
  <a href="#oxcaml-tour">OxCaml tour</a> ·
  <a href="#libraries">Libraries</a> ·
  <a href="#quick-start">Quick start</a> ·
  <a href="#performance">Performance</a> ·
  <a href="#documentation">Docs</a>
</p>

---

tradecaml is a charting framework for professional trading: order flow,
market profile and order-book depth at full speed, with panes, drawings and
data feeds, built so you can add your own series and studies. It covers what
a desk would actually use, not TradingView's long tail of retail indicators
([scope](docs/scope.md)). It's also a showcase of what OxCaml, Jane Street's
branch of OCaml, adds for performance-critical code. Each library in the repo
is small, documented and tested. Each one teaches one or two of the language
features alongside a topic that comes up in trading-firm interviews: columnar
storage, streaming algorithms, order books, trade classification and
incremental computation.

## Drop-in for TradingView

If you embed TradingView's Charting Library, your datafeed already works.
`tradecaml.widget` takes the same options and answers the calls
integrations use most, so switching is a change of constructor:

```js
const widget = new tradecaml.widget({        // was: new TradingView.widget({
  container: "tv_chart_container", datafeed: Datafeed, symbol: "ACME", interval: "5", theme: "Dark",
});
widget.onChartReady(() => {
  const chart = widget.activeChart();
  chart.createStudy("VWAP");
  chart.setChartType(1);                       // TradingView's numbers: 1 is candles
  chart.onIntervalChanged().subscribe(null, r => console.log("now", r));
});
widget.save(layout => localStorage.layout = JSON.stringify(layout));
```

- **Datafeed:** `onReady`, `resolveSymbol`, `getBars` (with `countBack`, paging back until `noData`), and `subscribeBars`/`unsubscribeBars`.
- **Multi-chart layouts:** `setLayout("4")` and the rest of TradingView's grids, `chart(i)`, the active chart, and linked crosshair, time range, symbol and interval.
- **Widget:** `onChartReady`, `activeChart()`, `setSymbol`, `setResolution`, `setChartType`, `createStudy`, `removeEntity`, `getAllStudies`, change subscriptions, `changeTheme`, `save`/`load` and `remove`.
- **Everything else:** footprint, heatmap, TPO, drawings and scales are on `widget.tradecaml`.

The package ships TypeScript types ([`dist/tradecaml.d.ts`](dist/tradecaml.d.ts)), and a
working example with a TradingView-shaped mock feed is in [`dist/tradingview.html`](dist/tradingview.html). The full
mapping is in [docs/api.md](docs/api.md#tradingview-compatibility).

### Scope

The compatibility layer is there so switching is cheap. It isn't a promise to
copy TradingView's catalogue. Most of that catalogue is variations on a few
cores: weighted averages, smoothed change, bands, rolling extremes, true
range and volume-weighted sums. tradecaml ships strong fundamentals instead:
- those cores, fast and composable, so the n variations are a few lines of
  user code
- great tooling around them
- a small set of pre-made charts a professional desk uses as they are:
  footprint, heatmap, profiles, the order book and microstructure views

The classic retail chart types and indicators stay for compatibility, get
fixes only, and may move out of the core later.
[What we build and what we don't →](docs/scope.md)

**Next:**
- **Framework API:** done in OCaml: composable `ta` kernels and custom studies ([`Kernel`](src/ta/kernel.mli), `Indicator.Custom`), and tracks of your own timestamped data such as fills, inventory and P&L ([`Track`](src/engine/track.mli)). The full API is in [Bonsai](bonsai/README.md) too: indicators, tracks, drawing tools and feeds. Still to come: the same from JavaScript.
- **Microstructure views:** anchored VWAP, cumulative volume delta, book imbalance, spread and depth, markouts, inventory and P&L, latency histograms.
- **Real data:** level-2 and trade feed interfaces, with error handling and retries.
- **Time:** time zones and exchange calendars.

## Gallery

<table>
  <tr>
    <td width="50%"><a href="docs/chart-types.md#footprint"><img src="docs/img/footprint.png" alt="Footprint chart"></a><br><b>Footprint.</b> Bid × ask per price, delta shading, POC and diagonal imbalances.</td>
    <td width="50%"><a href="docs/chart-types.md#liquidity-heatmap"><img src="docs/img/heatmap.png" alt="Liquidity heatmap"></a><br><b>Liquidity heatmap.</b> Order-book depth over time, with walls, prints and the live book.</td>
  </tr>
  <tr>
    <td><a href="docs/chart-types.md#session-volume-profile-and-tpo"><img src="docs/img/tpo.png" alt="TPO"></a><br><b>TPO.</b> Time at price per session, coloured early to late.</td>
    <td><a href="docs/chart-types.md#session-volume-profile-and-tpo"><img src="docs/img/svp.png" alt="Session volume profile"></a><br><b>Session volume profile.</b> Value area and POC per day.</td>
  </tr>
  <tr>
    <td><a href="docs/chart-types.md#renko-line-break-kagi-point--figure"><img src="docs/img/kagi.png" alt="Kagi"></a><br><b>Kagi</b> (compatibility). Yang and yin thickness from shoulders and waists.</td>
    <td><a href="docs/chart-types.md#renko-line-break-kagi-point--figure"><img src="docs/img/renko.png" alt="Renko"></a><br><b>Renko</b> (compatibility). Bricks that form live from the tick stream.</td>
  </tr>
</table>

Also: candles, hollow and volume candles, OHLC bars, high-low, columns, line,
step, markers, area, HLC area, baseline and a visible-range volume profile,
on regular, log, percent and indexed price scales, with VWAP. Drawing tools
cover trend lines, rays, levels and rectangles.

Kagi and Renko above, point & figure, line break, Heikin-Ashi,
Fibonacci retracements, and the SMA, EMA, Bollinger, RSI and MACD indicators
are there for TradingView compatibility ([scope](docs/scope.md)).
[All chart types →](docs/chart-types.md)

## OxCaml tour

Where each feature is used, and what it buys.

| Feature | Where to look | What it buys |
|---|---|---|
| **`[@zero_alloc]`, checked** | 73 functions across [`colstore`](src/colstore), [`downsample`](src/downsample), [`market`](src/market), [`ta`](src/ta), [`engine`](src/engine) and [`lob`](src/lob): `Lod.compute`, `Candles.compute`, `Bars.tick`, `Indicator.advance`, every `Kernel`, every order-book operation… | A release build **fails** if a per-frame or per-tick function could allocate. GC pauses can't creep into the render loop unnoticed. |
| **`[@zero_alloc assume]`, sparingly** | [`Grow`](src/colstore/grow.mli), `Column.extend`, `Pyramid.add_level`, `Candles.add_levels`, `Lob`'s four growth paths | Growth is the one honest exception, kept in a few `[@inline never]` slow paths. `grep "zero_alloc assume"` lists them all. |
| **Unboxed floats, `float#`** | [`Series.lower_bound`](src/colstore/series.mli), [`Indicator.window_sum`](src/ta/indicator.ml), `Lod`'s zoom level | Floats cross non-inlined calls without a heap box. That's what makes the checks above pass. |
| **Unboxed tuples, `#(a, b)`** | [`Model.visible_range`](src/engine/model.ml) | The engine's hottest query returns two ints with no allocation. |
| **Kinds, `type t : mutable_data`** | 14 interfaces: `Column`, `Bars`, `Series`, `Model`… | Tells the checker an abstract type is never a float, so arrays of it need no float-array checks. |
| **OxCaml → JavaScript** | [`src/web`](src/web), [`src/js`](src/js) | The same unboxed, kind-annotated engine runs natively and in the browser through js_of_ocaml 6.3+ox. The bundle is 72 KB gzip with no Printf and no polymorphic compare, enforced by [`scripts/bundle.sh`](scripts/bundle.sh). |
| **Bonsai** | [`bonsai/`](bonsai) | An optional Bonsai v0.18 component (indicators, tracks, drawing tools, feeds) and example app. |

The release-only check is set up in the root [`dune`](dune) file. Dev builds
compile without cross-module optimisation info, so every call would look like
it allocates there.

## Libraries

Each library depends only on those above it, and every module has an `.mli`.

```mermaid
graph LR
  colstore --> downsample
  scale --> downsample
  colstore --> market
  colstore --> lob
  scale --> market
  market --> ta
  downsample --> engine
  market --> engine
  ta --> engine
  engine --> tradecaml["tradecaml (umbrella)"] --> web --> js["js (bundle)"]
  lob --> tradecaml
  colstore --> md --> tradecaml
  keys --> tradecaml
  colstore --> table --> tradecaml
  scale --> table
  web --> bonsai
```

| Library | What's in it | Interview topics |
|---|---|---|
| [**colstore**](src/colstore/README.md) | Chunked columns, line series, min/max pyramids | Columnar layout, amortised growth, range-query trees |
| [**scale**](src/scale/README.md) | Viewports, axis ticks, Printf-free formatting | Tick algorithms, exact float formatting |
| [**downsample**](src/downsample/README.md) | M4 level of detail with zoom-level caches | Lossless downsampling, cache invalidation |
| [**market**](src/market/README.md) | OHLCV bars, intervals, GARCH prices, order books, footprints | Order books, tick-rule classification, resampling |
| [**lob**](src/lob/README.md) | Limit order book and matching engine: limit, market, IOC, FOK, cancel, amend | Price-time priority, object pools, open addressing, tail latency |
| [**md**](src/md/README.md) | Market data model: instruments in integer ticks and lots, a trade tape, a level-2 depth book with bounded memory | Fixed-point prices, ring buffers, change tracking for several readers |
| [**ta**](src/ta/README.md) | Composable kernels (rolling windows, EMA/RMA, WMA, standard deviation, rolling extremes, true range, running sums), custom studies, and SMA, EMA, Bollinger, RSI, MACD, VWAP | Streaming and online algorithms, sliding Welford, rolling extremes |
| [**engine**](src/engine/README.md) | Model, candles, profiles, sessions, bricks, drawings, feeds, tracks | State machines, incremental view maintenance |
| [**keys**](src/keys/README.md) | Headless keymaps with chord sequences, a fuzzy matcher with top-k, a command registry for palettes and command lines | Scoped key sequences, dynamic programming, bounded heaps |
| [**table**](src/table/README.md) | Headless data table: sort, filter, group and aggregate over 100k+ live rows, with a row window for virtualised rendering | Incremental view maintenance, Fenwick trees, order-statistic blocks |
| [**web**](src/web/README.md) | The `Chart` widget, WebGPU and Canvas 2D backends | GPU instancing, layered rendering, FFI |

### Roadmap: beyond charting

Charting is the first of a set of OxCaml trading fundamentals that don't
exist in OCaml yet. A search of the opam index (November 2026) found no ITCH,
SBE or FIX decoders, no backtester, and no options or vol library. The next
three come in this order, each feeding the next. Charting comes first and is
the current focus. The [full roadmap](docs/roadmap.md) has the technical
detail, including the widget kit and the premade terminal tools (in Bonsai
and `Bonsai_term`) that come first.

Each library is held to the same bar as the chart: as fast as the hardware
allows, with `[@zero_alloc]` checks and a published benchmark. Each is also as
simple as possible: a small `.mli`, no frameworks, and one obvious way to do
each thing.

| | Library | What it is | Interview topics |
|---|---|---|---|
| 1 | **feed** | Zero-allocation decoders for Nasdaq TotalView-ITCH 5.0, CME MDP 3.0 (SBE) and Databento DBN, plus a normalised L3/L2 book builder with gap detection and recovery. It gives the heatmap and footprint real data. | Binary protocols, sequence numbers and recovery, cache-friendly book building |
| 2 | **sim** | A deterministic exchange simulator and backtester. It replays `feed` data through `lob`, places your orders in the queue, and models latency, fees and rebates. It reports markouts, fill rates, inventory and P&L, and runs parallel parameter sweeps. | Queue position, adverse selection, why backtests lie, discrete-event simulation |
| 3 | **vol** | Black-Scholes and Black-76 pricing and greeks, the "Let's Be Rational" implied-vol solver, SVI/SSVI surfaces with no-arbitrage checks, and position greeks on `Incremental`. It adds a smile and surface view to the chart. | Put-call parity, greeks, smile dynamics, root finding, arbitrage constraints |

Runners-up: a FIX engine for order entry, and a real-time risk and P&L
service once `sim` and `vol` can feed it. These are fundamentals in the same
sense as [scope](docs/scope.md): the cores done well, not a catalogue.

## Quick start

```bash
scripts/build.sh @demo
```

```bash
python3 -m http.server 8765 --directory _build/default
```

Then open <http://localhost:8765/demo/index.html>, or <http://localhost:8765/demo/gallery.html> for a tour of the libraries on live BTC/USDT from Binance's public market data (no key needed). Try `?style=footprint`,
`?style=kagi` or `?style=heatmap`, and `&theme=light`. `?mm=1` adds a toy market maker's fills, inventory and P&L as tracks. The OxCaml switch is
project-local; [docs/building.md](docs/building.md) has the one-time setup.

```ocaml
let chart = Chart.create_candles ~parent ~name:"UREA · 1m" bars in
Chart.set_chart_style chart Style.Footprint;
ignore (Chart.add_indicator chart (Ema 50));
Chart.connect chart (Feed.synthetic ~now ~defer ~every Feed.samples) ~symbol:"UREA"
  ~interval:(Interval.Minutes 1)
```

The same chart in JavaScript, and the feed, drawing and indicator APIs, are
covered in [docs/api.md](docs/api.md).

## Performance

Engine time per frame, 1M points or bars, M4 Pro, release build:

| | Native p50 | JS (Node) p50 |
|---|---|---|
| Line, panning with all 1M points in view | 0.054 ms | 0.076 ms |
| Line, zoom sweep | 0.081 ms | 0.145 ms |
| Candles, panning with all 1M bars in view (merged ×4096) | 0.004 ms | 0.018 ms |
| Six indicators on a live tick | 0.001 ms | 0.004 ms |
| Backfilling 2,000 bars onto 1M (chunked storage) | 3.2 ms | 18 ms |
| Matching engine, steady state (169k resting orders) | 76 ns/order, 0 words allocated | — |

In the browser, a full candle frame with four indicators over 1M bars takes
0.6 ms p50 (Canvas 2D).

**Against TradingView's Lightweight Charts 5.2.1**, in the same page with the
same bars ([method and full table](docs/performance.md#against-lightweight-charts-candles)):

| 1M candles | tradecaml | Lightweight Charts |
|---|---|---|
| Live ticks (new bar every 10 frames) | 120 fps | 2–3 fps |
| All bars in view, panning | 120 fps | 2 fps |
| Zoom 20,000 ↔ 280 bars | 120 fps, no slow frames | 116 fps, 11–16 slow frames |
| Load | 121–145 ms | 917–1,027 ms |
| JS heap | 148–166 MB | 0.9–2.3 GB |

At 100k candles Lightweight Charts runs live ticks at 29 fps (tradecaml:
120, with a 26 MB heap). At 10k and below, both hold 120 fps throughout.

How it stays that fast, and every benchmark: [docs/performance.md](docs/performance.md).

## Documentation

| | |
|---|---|
| [Chart types](docs/chart-types.md) | Every style and how it's built: footprint, heatmap, SVP/TPO, Renko, Kagi, P&F… |
| [API](docs/api.md) | OCaml and JavaScript, data feeds, drawing tools |
| [Performance](docs/performance.md) | Viewport culling, M4, cached bins, pyramids, chunked storage, benchmarks |
| [Building](docs/building.md) | The OxCaml switch, cool builds, macOS toolchain notes |
| [Known gaps](docs/known-gaps.md) | What's missing or approximate |
| [Scope](docs/scope.md) | What we build and what we don't: fundamentals over a catalogue |
| [Roadmap](docs/roadmap.md) | What comes next and how: market data model, widget kit (sparklines, tables, ladder), workspace, then `feed`, `sim`, `vol` |
| [Bonsai component](bonsai/README.md) | Using tradecaml from Bonsai |

Market data in the demo is synthetic: fictional agrichem symbols from a
deterministic generator, not real prices.

## Licence

[MIT](LICENSE). The vendored [`ppx_css`](.oxcaml/vendor/ppx_css) keeps its own MIT licence (Jane Street).
