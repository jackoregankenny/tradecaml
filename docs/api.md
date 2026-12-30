[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# Put a chart on a page

Use a line for pairs of numbers, or candles for price bars. A bar gives the first,
highest, lowest and last price in an interval and the volume, how much traded.
Start with [OCaml](#ocaml), [JavaScript](#javascript) or an existing
[TradingView data feed](#tradingview-compatibility).

Give the chart a box with a width and height. For bars, pass arrays of equal length,
oldest bar first. Times must increase and count seconds since 1970 in UTC.
[TradingView bars use milliseconds](#tradingview-compatibility).

## OCaml

[Set up the page](../src/web/README.md#a-chart) with `tradecaml` and `tradecaml-web`.
Open `Tradecaml` and `Tradecaml_web`. Here `parent` is the box on the page.
[See a complete program](../examples/page/page.ml) or [all the calls](../src/web/chart.mli).

| To do this | Call |
|---|---|
| Start a candle chart | `Chart.create_candles` with `Bars.of_arrays` |
| Add a trade to the current bar | `Chart.tick` with one price and amount |
| Start the next bar | `Chart.append_bar` with one set of values |
| Draw a calculation over the prices or below them | `Chart.add_indicator`. Keep the result to pass to `Chart.remove_indicator` |
| Show your own trades or holdings | `Chart.add_track`, then `Track.add` for each point and `Chart.invalidate` to redraw |
| Draw a line | `Chart.create` with `Series.of_arrays`, then `Chart.append` for new points |

These are separate examples of the calls. The custom calculation, Stochastic %K, shows
where the last price sits in the range of the last 14 bars. It gives 50 for a flat range.
The tracks mark fills (your trades) on the chart and show how much you hold below it.
Their times can repeat but can’t go backwards.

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

[Build your own indicator](../src/ta/README.md#make-your-own) or
[choose a chart style](chart-types.md).

## JavaScript

Download [tradecaml.js](https://jackoregankenny.github.io/tradecaml/tradecaml.js) and
its [TypeScript definitions](https://jackoregankenny.github.io/tradecaml/tradecaml.d.ts).
You don’t need OxCaml. Load the file with a script tag to get the global `tradecaml`.
It isn’t on npm yet. To build it yourself, run `scripts/bundle.sh`, which makes
`dist/tradecaml.js`.

Here `el` is your box. Choose either chart. Use arrays when you create a chart or call
`setData` and single values when you add a trade, bar or point.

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

`fit` shows everything. `reset` on a candle chart returns to the latest bars.
An indicator is a calculation such as a moving average. `addIndicator` returns the id
to remove it later. [What each indicator shows](chart-types.md#indicators-and-panes).

## Time zones

Labels show UTC until you choose a zone. This changes only the labels. Keep giving
the chart UTC times.

```ocaml
Chart.set_time_zone chart Zone.new_york
```

```js
tradecaml.candleChart(el, { ...bars, timeZone: "America/New_York" });
candles.setTimeZone("Europe/London");
```

In JavaScript you can use `UTC`, `America/New_York`, `America/Chicago`, `Europe/London`,
`Europe/Berlin`, `Asia/Tokyo`, `Asia/Hong_Kong` and `Australia/Sydney`. Any other name
raises an error. In OCaml you can [make your own zone](../src/cal/README.md). Clock changes
are handled. Daily and weekly bars keep their own dates.

## Trades and orders

Price bars alone give you candles. For a [footprint](chart-types.md#footprint), give
the chart a tape, the list of trades in time order. Times can repeat. For a
[heatmap](chart-types.md#liquidity-heatmap), give it a snapshot of the orders
waiting at each price whenever the book changes.

```ocaml
let tape = Trades.create () in
Trades.append tape ~time ~price ~size ~side:Sell;
Chart.set_trades ~tick:0.25 chart tape;
Chart.tick chart ~side:Buy ~price ~volume;

let book = Book.create ~tick:0.25 ~row0:19800 ~rows:400 bars in
Chart.set_book chart book;
Book.record book depth;
Chart.invalidate chart
```

Use the same `bars` you gave the chart. Here the first price is 19,800 ticks of
0.25 each, or 4,950. Use those ticks in [Depth](../src/md/depth.mli) and keep the
same unit of size, called a lot, throughout. `Book.record` takes the current bar.
Use `Book.record_at book ~i depth` for an earlier bar.

```js
candles.setTrades([{time, price, size, side: "sell"}], 0.25);
candles.tick(price, volume, "buy");
candles.recordDepth(0.25, 19800, [12, 4, 0, -6]);
```

Each JavaScript snapshot lists every price in the book. Here there are bids for 12
lots at 4,950 and 4 at 4,950.25, then an empty price and an offer of 6 at 4,950.75.
The bars beside the price axis always show the last snapshot. The shaded column keeps
the most seen at each price since its bar began. Keep the same tick, first price in
ticks and number of rows (1 to 8,192). Use whole lots up to 2,147,483,647 per price.

Many exchanges send numbers as text, like `"0.35"`. Turn them into numbers first, with
`Number(...)`. The chart refuses text, because JavaScript would join two sizes, `"2"`
and `"3"`, into `"23"`. When it refuses something, nothing changes.

The 0.25 after the trades is the footprint’s tick, the price step each row covers. Give
your market’s own to see every price. If you leave it out, the chart picks a step from
how far recent bars moved.

Setting trades replaces the tape and leaves the bar totals alone. Each live trade
then goes into both the tape and the bar. In OCaml the chart appends to the tape you
passed in. After adding older trades with `Trades.prepend`, call `Chart.set_trades`
again. Replacing the bars clears the tape and book.

If a live trade is reported a moment late, it counts in its bar at the time of the
trade before it. Trades for a bar that has already closed are left out.

The chart keeps every live trade, about 33 bytes each, so you can switch to a footprint
at any time. That’s 33 MB for a million trades. To let them go, set an empty tape.

Leave out the side if you don’t know it. The chart then guesses from price changes.
In JavaScript the choices are `"buy"`, `"sell"` and `"unknown"`.

## Data feeds

To load bars as you scroll and follow live trades, give a candle chart a feed, a symbol
(the code for what you’re trading) and an interval. Choose `1m`, `5m`, `15m`, `30m`,
`1H`, `4H`, `D` or `W` for minutes, hours, days or weeks.

| Function you supply | What to do |
|---|---|
| `history` | Give `done` the last `count` bars strictly before `before`, oldest first. `Infinity` asks for the latest. Fewer bars mean there are no more |
| `subscribe` | Call `onTrade` with time, price, volume and optionally the side, in time order. Return a function that stops the updates |

Fill in the fetch and connection calls for your feed.

```js
const chart = tradecaml.candleChart(el, {
  datafeed: {
    history(symbol, interval, before, count, done) { fetchBars(...).then(done) },  // done({time, open, high, low, close, volume})
    subscribe(symbol, interval, onTrade) { const ws = ...; return () => ws.close() },  // onTrade(time, price, volume, side)
  },
  symbol: "UREA", interval: "15m" });
chart.setSymbol("DAP"); chart.setInterval("1H"); chart.onFeedEvent(e => ...);  // loading, loaded, prepended, live
```

In OCaml call `live.trade ~time ~price ~volume` or
`live.trade_with_side ~side:Sell ~time ~price ~volume`.

[`Feed.session`](../src/engine/feed.mli) works without a screen. `Feed.load` asks for the
newest bars, 2,000 unless you say otherwise. Call `Feed.backfill` whenever the view moves.
It asks for older bars when you’re within one screen of the left edge and keeps the same
bars in view. The web chart makes both calls for you.

It ignores late replies after a change of symbol or interval. Live
trades update the current bar or start a later one, and the first trade in a new listing
starts its first bar. Trades from earlier bars are ignored.

Loading older bars updates indicators and the stored groups of candles. Drawings stay
with their times. For repeatable made-up prices use `Feed.synthetic` with `Feed.samples`
or `tradecaml.syntheticFeed()`. The fertiliser and chemical symbols are fictional.

## Drawing tools

`Chart.set_tool` in OCaml or `setTool` in JavaScript chooses a tool for one drawing.
The [chart demo](../demo/speed.html) uses ordinary HTML buttons. Supply your own toolbar.

```ocaml
Chart.set_tool chart (Some Drawing.Fib);
Chart.set_on_drawings_change chart (fun () -> save (Drawing.to_string (Chart.drawings chart)))
```

| To do this | On the price chart |
|---|---|
| Place a horizontal or vertical line | Click once |
| Place a trend line, ray, rectangle or Fibonacci retracement (labelled levels from 0 to 1) | Click twice |
| Select or move | Click to select. Drag a handle to move one end or the body to move the whole drawing in whole bars |
| Remove or cancel | Delete removes the selection. Escape cancels |
| Snap to a price | Turn on the magnet to use the first, highest, lowest or last price of a bar |

Each point has a time and price. Drawings can extend past the last bar.
Save one line of text per drawing with `Drawing.to_string` and restore with
`Drawing.of_string`. JavaScript uses `getDrawings` and `setDrawings`. The demo saves
them in `localStorage`. The [drawing code](../src/engine/drawing.mli) handles shapes,
picking, snapping and saving. Tests check these separately from the browser.

## TradingView compatibility

If you use TradingView’s Charting Library, replace `new TradingView.widget(...)` with
`new tradecaml.widget(...)` or `tradecaml.widget(options)` for the calls below.
It uses the same chart as `candleChart`. It ignores options it doesn’t recognise.
Serve `dist/` and open [tradingview.html](../dist/tradingview.html) to try it.

```js
const widget = new tradecaml.widget({ container, datafeed, symbol: "ACME", interval: "5",
  layout: "4", sync: { time: true } });
widget.onChartReady(() => {
  widget.chart(1).setResolution("60");
  widget.chart(2).setSymbol("GLOBEX");
});
```

| Option | What to pass |
|---|---|
| `container` or `container_id` | A page element or its id |
| `datafeed` | Your Charting Library JavaScript feed |
| `symbol` | The starting code, such as `"ACME"` |
| `interval` | Minutes such as `"1"`, `"5"`, `"60"` or `"240"`, or `"1D"` or `"1W"` |
| `theme` | `"Dark"` or `"Light"` |
| `renderer` | `"webgpu"` or `"canvas"` |
| `timezone` | [One of these names](#time-zones), or `"Etc/UTC"`. For any other the chart shows UTC and leaves a warning in the console |
| `layout` and `sync` | tradecaml’s own options for arranging and linking charts |

### Calls to your feed

| Call | What happens |
|---|---|
| `onReady(cb)` | Runs first. The chart connects when you answer |
| `resolveSymbol(name, ok, err)` | Saves the details for each symbol. On error the chart shows no bars |
| `getBars(info, res, {from, to, countBack, firstDataRequest}, ok, err)` | Asks for 2,000 bars at a time, going backwards. Send fewer without `noData` and the chart asks for the rest from further back, up to eight more times. `noData` stops it |
| `subscribeBars(info, res, onTick, guid, reset)` | `onTick(bar)` replaces the current bar at the same time, adds a later one and ignores older ones |
| `unsubscribeBars(guid)` | Runs when the symbol or interval changes and on `remove` |
| `searchSymbols` | Never called. There’s no search box yet |

**Use seconds for `from` and `to`, milliseconds for each bar’s `time`.** Volume is optional.

### Control the widget

| Call | What happens |
|---|---|
| `onChartReady(cb)`, `headerReady()` | Calls `cb` after the first bars load. The header promise resolves immediately because there’s no header |
| `activeChart()`, `chart(index)` | Get one chart. `chart()` gives the active one |
| `setLayout(name)`, `layout()`, `chartsCount()` | Change or read the layout and count charts. New charts copy the active symbol and interval. Extra ones are removed |
| `activeChartIndex()`, `setActiveChart(i)` | Read or change the active chart. Clicking also selects it. An outline marks it among several charts |
| `subscribe(event, cb)`, `unsubscribe(event, cb)` | Listen for `"layout_changed"` or `"activeChartChanged"` (with the new index) |
| `sync()`, `setSync({symbol, interval, crosshair, time})` | Read the links or pass just the ones to change |
| `setSymbol(s, r, cb)` | Set the active symbol and interval and call `cb` once the bars arrive |
| `changeTheme("Dark")` or `changeTheme("Light")` | Changes the theme and returns a promise |
| `save(cb)`, `load(state)` | Save or restore plain JSON |
| `remove()` | Destroy every chart |

A save holds `{layout, charts: [chart…]}`. Each chart has
`{symbol, interval, chartType, studies: [{name, inputs}], drawings}`. The first chart’s fields also appear at the top
level so earlier single-chart saves still work.

### Control one chart

| Call | What happens |
|---|---|
| `symbol()`, `resolution()`, `setSymbol(s, cb)`, `setResolution(r, cb)` | Read or change the code and interval. `cb` runs after loading |
| `chartType()`, `setChartType(n)` | Read or change the style by number. For a style name use `chart(i).tradecaml.setStyle("footprint")` |
| `createStudy(name, overlay, lock, inputs)` | Add a calculation. Returns a promise for an id. It reads numeric inputs in order from an array or object. It ignores `overlay` and `lock` |
| `removeEntity(id)`, `removeAllStudies()`, `getAllStudies()` | Remove one, clear or list calculations |
| `onSymbolChanged()`, `onIntervalChanged()` | Use `subscribe(context, cb)`, `unsubscribe` and `unsubscribeAll` on the result |
| `resetData()` | Reload the current symbol |
| `getVisibleRange()`, `setVisibleRange({from, to})` | Read or set the times in seconds, estimating beyond the data. Setting returns a promise |
| `chart(i).tradecaml`, `widget.tradecaml` | Use calls such as `setStyle("footprint")`, `setScale("log")` and `setTool("fib")`. The widget shortcut uses the first chart |

| Number | Style | Number | Style | Number | Style |
|---|---|---|---|---|---|
| 0 | Bars | 1 | Candles | 2 | Line |
| 3 | Area | 4 | Renko | 5 | Kagi |
| 6 | Point & figure | 7 | Line break | 8 | Heikin Ashi |
| 9 | Hollow | 10 | Baseline | 12 | High-low |
| 13 | Columns | 14 | Line with markers | 15 | Step |
| 16 | HLC area | 19 | Volume candles | | |

Use `Moving Average`, `Moving Average Exponential`, `Bollinger Bands`,
`Relative Strength Index`, `MACD`, `VWAP`, `Volume` or `Volume Profile Visible Range`.
Unsupported names reject the promise. [Why the list is short](scope.md).

### Arrange and link charts

| Layout | Arrangement |
|---|---|
| `s` | One chart |
| `2h`, `3h` | Two or three side by side |
| `2v`, `3v` | Two or three stacked |
| `2-1`, `1-2`, `1-3` | Two over one, one over two or one over three |
| `3s` | One tall chart on the left and two on the right |
| `4`, `6`, `8` | A grid of four, six or eight |

Only `crosshair` starts on. It shows the time under the pointer in the other charts.
Each legend shows the bar containing that time. Turn on `time` to share the visible
range as you drag or zoom, even across intervals. Charts load older bars as needed.
A chart joining the group takes the active chart’s range.

Link `symbol` or `interval` to change it everywhere. On a chart, `setSymbol` fires
`onSymbolChanged` and `setResolution` fires `onIntervalChanged` on each affected chart.

### Limits

Set layouts and links in code. There’s no toolbar, header, symbol search, time zone
menu, alerts or translations. There are no study overrides, settings windows,
`createShape` or drawing styles.
