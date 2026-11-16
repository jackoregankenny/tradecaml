[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# API

## OCaml

OCaml (js_of_ocaml):

```ocaml
let chart = Chart.create_candles ~parent ~name:"ZC1! · 1m" (Bars.of_arrays ~time ~open_ ~high ~low ~close ~volume) in
Chart.tick chart ~price ~volume                                   (* a trade in the forming bar *)
Chart.append_bar chart ~time ~open_ ~high ~low ~close ~volume     (* the next bar *)
let rsi = Chart.add_indicator chart (Rsi 14) in                   (* a pane of its own *)
ignore (Chart.add_indicator chart (Ema 50));                      (* over the price *)
Chart.remove_indicator chart rsi

(* Your own study from the ta kernels: Stochastic %K 14, in its own pane. *)
let stoch = Indicator.Custom {
  name = "%K 14"; outputs = [| ("%K", Indicator.Line) |]; hidden = 2; overlay = false;
  range = Some (0., 100.); levels = [| 20.; 80. |]; warmup = 14;
  compute = (fun b ~outs ~hidden ~from ~n ->
    let hh = hidden.(0) and ll = hidden.(1) and c = Bars.unsafe_close b in
    Kernel.highest ~src:(Bars.unsafe_high b) ~dst:hh ~first:0 ~p:14 ~from ~n;
    Kernel.lowest ~src:(Bars.unsafe_low b) ~dst:ll ~first:0 ~p:14 ~from ~n;
    for i = from to n - 1 do
      let h = Column.get hh i and l = Column.get ll i in
      Column.set outs.(0) i (if h > l then 100. *. (Column.get c i -. l) /. (h -. l) else 50.)
    done) } in
ignore (Chart.add_indicator chart stoch);

(* Your own timestamped data: fills on the price, inventory in a pane. *)
let buys = Track.create ~name:"Buys" ~overlay:true Track.Buys in
let inventory = Track.create ~name:"Inventory" ~overlay:false Track.Step in
Chart.add_track chart buys;
Chart.add_track chart inventory;
Track.add buys ~time:fill_time fill_price;     (* times non-decreasing *)
Track.add inventory ~time:fill_time position;
Chart.invalidate chart

let chart = Chart.create ~parent ~theme:Theme.dark (Series.of_arrays xs ys) in
Chart.append chart x y   (* the view follows the latest point *)
```

## Data feeds

A candle chart can take its bars from a feed, by symbol and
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

## Drawing tools

Trend line, ray, horizontal and vertical line, rectangle and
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

## JavaScript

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

## TradingView compatibility

`tradecaml.widget(options)` (or `new tradecaml.widget(...)`) is a drop-in for
`new TradingView.widget(...)` from the Charting Library, for the parts
integrations use most. It runs on the same engine as `candleChart`.

**Options:** `container` (an element or its id; `container_id` also works),
`datafeed`, `symbol`, `interval` (a resolution: `"1"`, `"5"`, `"60"`,
`"240"`, `"1D"`, `"1W"`…), `theme` (`"Dark"` / `"Light"`), and `renderer`
(`"webgpu"` / `"canvas"`). Two options are tradecaml's own: `layout`, the
first multi-chart layout, and `sync`, which charts to link (see below).
Options it doesn't know are ignored.

**Datafeed: the Charting Library's JS API, unchanged.**

| Call | What tradecaml does |
|---|---|
| `onReady(cb)` | Called first. The chart connects once it answers. |
| `resolveSymbol(name, ok, err)` | Once per symbol, cached. On error, the chart shows no bars. |
| `getBars(info, res, {from, to, countBack, firstDataRequest}, ok, err)` | Pages of 2,000 bars back from the first one shown. If a page comes back short without `noData`, it asks again further back (up to 8 times) and stops at `noData`. Times are in ms; any `volume` field is optional. |
| `subscribeBars(info, res, onTick, guid, reset)` | `onTick(bar)` with the forming bar's time replaces it, a later time appends a bar, and an older time is ignored. |
| `unsubscribeBars(guid)` | Called on a symbol or interval change, and on `remove`. |
| `searchSymbols` | Not called yet: there's no symbol search UI. |

**Widget and chart API.**

| Call | Notes |
|---|---|
| `onChartReady(cb)`, `headerReady()` | `cb` runs after the first bars load. `headerReady` resolves at once (there's no header). |
| `activeChart()`, `chart(index)` | The chart API below. `chart()` without an index is the active chart. |
| `setLayout(name)`, `layout()`, `chartsCount()` | Layouts by TradingView's names (see below). New charts open on the active chart's symbol and interval; charts past the new count are removed. |
| `activeChartIndex()`, `setActiveChart(i)` | Clicking a chart also makes it active; it's outlined when there's more than one. |
| `subscribe(event, cb)`, `unsubscribe(event, cb)` | `"layout_changed"` and `"activeChartChanged"` (with the new index). |
| `sync()`, `setSync({symbol, interval, crosshair, time})` | tradecaml's own, for what TradingView's layout toolbar links. Give only the keys to change. |
| `symbol()`, `resolution()`, `setSymbol(s, cb)`, `setResolution(r, cb)` | `cb` runs once the new bars are in. `widget.setSymbol(s, r, cb)` also works. |
| `chartType()`, `setChartType(n)` | TradingView's numbers: 0 bars, 1 candles, 2 line, 3 area, 4 Renko, 5 Kagi, 6 point & figure, 7 line break, 8 Heikin Ashi, 9 hollow, 10 baseline, 12 high-low, 13 columns, 14 line with markers, 15 step, 16 HLC area, 19 volume candles. A tradecaml style name also works. |
| `createStudy(name, overlay, lock, inputs)` | Returns a promise of an id. Supports "Moving Average", "Moving Average Exponential", "Bollinger Bands", "Relative Strength Index", "MACD", "VWAP", "Volume" and "Volume Profile Visible Range". Inputs can be an array or an object, read as numbers in order. Other names reject the promise. That's by design: the long tail of named studies isn't planned ([scope](scope.md)). |
| `removeEntity(id)`, `removeAllStudies()`, `getAllStudies()` | |
| `onSymbolChanged()`, `onIntervalChanged()` | `subscribe(context, cb)`, `unsubscribe`, `unsubscribeAll`. |
| `resetData()` | Reloads the current symbol. |
| `getVisibleRange()`, `setVisibleRange({from, to})` | In seconds, extrapolated past the data. `setVisibleRange` returns a promise. |
| `changeTheme("Dark" \| "Light")` | Returns a promise. |
| `save(cb)`, `load(state)` | Plain JSON: `{layout, charts: [chart…]}`, with the first chart's `{symbol, interval, chartType, studies: [{name, inputs}], drawings}` also at the top level, so a single-chart save loads as before. |
| `remove()` | Destroys every chart. |
| `chart(i).tradecaml`, `widget.tradecaml` | Everything else, on that chart (`widget.tradecaml` is the first): `setStyle("footprint")`, `setScale("log")`, `setTool("fib")`… |

**Layouts.** One chart (`"s"`); two side by side (`"2h"`) or stacked
(`"2v"`); three side by side (`"3h"`), stacked (`"3v"`), two over one
(`"2-1"`), one over two (`"1-2"`), or one tall on the left with two on the
right (`"3s"`); one over three (`"1-3"`); and grids of four (`"4"`), six
(`"6"`) and eight (`"8"`).

**Linking.** As on TradingView, the crosshair is linked by default and
the rest is off:

- `crosshair`: the time under the pointer in one chart is drawn in the
  others, at the bar that holds it, and their legends show that bar.
- `time`: pan or zoom one chart and the others show the same time range,
  across intervals. Each loads older history as needed. A chart that loads
  takes the active chart's range.
- `symbol` and `interval`: changing one chart's symbol (or interval)
  changes it in every chart. `onSymbolChanged` fires on each.

```js
const widget = new tradecaml.widget({ container, datafeed, symbol: "ACME", interval: "5",
  layout: "4", sync: { time: true } });
widget.onChartReady(() => {
  widget.chart(1).setResolution("60");
  widget.chart(2).setSymbol("GLOBEX");
});
```

**Not there yet:** study overrides and settings dialogs, `createShape` and
drawing styles, symbol search, timezones, the toolbar/header (layouts and
linking are API-only), alerts and translations.

**Using the package.** In the page, `<script src="tradecaml.js">` defines
the global `tradecaml`. With a bundler, `import tradecaml from "tradecaml"`
gives the same object. Types are in `tradecaml.d.ts`. The demo is
`dist/tradingview.html`: serve `dist/` and open it.
