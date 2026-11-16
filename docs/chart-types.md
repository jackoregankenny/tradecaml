[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# Chart types

## The bar axis

Candles sit on a bar-index axis, as on TradingView: bar `i` is drawn at x = `i`,
so nights, weekends and holidays take no space, and times only label the axis.
Labels still fall on calendar boundaries (a day tick after a weekend reads
Monday's date). The chart opens on the last 150 bars (`?visible_bars`).
Double-click or Home returns there. Fit shows everything.

## Indicators and panes

SMA, EMA, Bollinger bands and VWAP draw over the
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

The set is deliberately small. Most named indicators are variations on a few
cores, so the plan is to expose those cores for you to compose rather than
add more names. New built-ins come only where a desk would use them as they
are ([scope](scope.md)).

## Price scales

The four TradingView modes:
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

## Bar styles

Candles, hollow candles, volume candles, Heikin Ashi, bars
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

## Footprint

<img src="img/footprint.png" alt="Footprint chart: bid and ask volume per price row" width="100%">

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

## Renko, line break, Kagi, point & figure

<table><tr><td><img src="img/renko.png" alt="Renko"></td><td><img src="img/kagi.png" alt="Kagi"></td></tr><tr><td><img src="img/line-break.png" alt="Line break"></td><td><img src="img/point-figure.png" alt="Point and figure"></td></tr></table>

These are kept for TradingView compatibility and get fixes only
([scope](scope.md)).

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

## Liquidity heatmap

<img src="img/heatmap.png" alt="Liquidity heatmap" width="100%">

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

## Session volume profile and TPO

<table><tr><td><img src="img/svp.png" alt="Session volume profile"></td><td><img src="img/tpo.png" alt="TPO"></td></tr></table>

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

## Visible-range volume profile

The visible-range volume profile shows volume at each price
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
