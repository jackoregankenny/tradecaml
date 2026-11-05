[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md)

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
