[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# What the charts can’t do yet

If you need real orders at each price, check the data limits first. The heatmap uses
made-up orders. The footprint chart only has real trades while it’s running live.

## What the pictures leave out

**The [heatmap](chart-types.md#liquidity-heatmap) doesn’t show a real order book.**
It can’t take a feed of the amounts waiting to buy and sell at each price yet. Each
column covers one bar, while Bookmap can show fractions of a second. Only the last
50,000 bars get columns. Loading older prices outside the grid rebuilds it. On Canvas 2D
a logarithmic price scale still stretches the image evenly.

**Past [footprints](chart-types.md#footprint) use made-up trades.** A price bar doesn’t
contain its individual trades and there’s no way to supply those for past bars yet.
Even live, trades arriving in the same frame count together at the last price, and the chart
guesses which side started them.

**Volume by price is approximate.** The [volume profile](chart-types.md#visible-range-volume-profile)
spreads each bar’s volume (how much traded) evenly across its price range. TradingView
can use shorter bars, which is more accurate for wide ranges. You can’t choose a fixed
range or pin the start to a time.

**[TPO](chart-types.md#session-volume-profile-and-tpo) shows coloured blocks instead of
TradingView’s letters.** You can’t mark the opening range (initial balance), pick out
prices reached in only one period (single prints) or split the view. Sessions use UTC.

**Price-only charts can change when you load older bars.** Renko, line break, Kagi
and point & figure turn closing prices into blocks called bricks. Adding history at
the front rebuilds every brick. We keep these for compatibility and
[only fix bugs](scope.md).

## Live prices and trading hours

**You handle feed errors and retries.** There’s no symbol search box. The chart doesn’t
use the automatic reconnect in [`md`](../src/md/README.md) or the trading calendars in
[`cal`](../src/cal/README.md).

**Times always show UTC.** The chart doesn’t know about holidays, shade trading hours
or leave space for missing times. It puts consecutive bars next to each other however
long the market was closed.

## Settings and drawing tools

| What you’ll notice | What you can do |
|---|---|
| An indicator’s settings are fixed when you add it | Remove and add it again to change a period. There’s no settings window |
| The panels below the chart forget their sizes | Resize them again. You can’t reorder them or move a calculation to another panel |
| Indicator panels always fit a regular scale automatically | Log and percentage scales are for price. To start the visible range at 100 use `setScale("indexed")` in code |
| The baseline stays halfway up the panel | You can’t drag it. Line styles also lack a dot at the closing price under the crosshair |
| Drawings all look alike | Draw on the price panel only. There’s no undo, colour or width choice, text, measuring tool or alert |
| A Bonsai tool can miss a click just after you choose it | Wait for the next Bonsai frame. A click in the same few milliseconds can come too soon. Switching tools halfway through discards the unfinished drawing |
| Chart grids have fixed divisions | Choose a layout and link charts [in code](api.md#arrange-and-link-charts). There’s no toolbar or draggable divider. A linked crosshair shares time only, leaving out the price |
| You can’t export a chart | There’s no chart export yet. You can [save drawings](api.md#drawing-tools) |

## Your own calculations and trades

**JavaScript can’t add custom indicators or tracks yet.** Use OCaml or Bonsai for
`Kernel`, `Indicator.Custom` and tracks, the lines and dots for your own data.
Each track below the price gets its own panel. Dot sizes are fixed and there’s no fill
between two lines. Brick charts hide tracks.

A point after the last bar’s interval waits until its bar arrives. Each new live point
uses four words of memory for two floating-point values. With steadily falling prices
`Kernel.highest` can read the entire period for each bar. With steadily rising prices
`lowest` can do the same.

**Adding older bars can change the last decimal places.** EMA, RSI and MACD use earlier
results to calculate the next one. After loading history the chart works forward from the
oldest bar and stops once new and old results agree to about ten digits. Later results can
differ from a full calculation by about that much.

## Pauses and memory use

| When | What we measured |
|---|---|
| Adding an indicator to a million bars | A visible pause of up to about 70 ms per indicator in the browser. It calculates every bar in one go |
| First showing a volume profile over a million bars | About 100 ms in the native program. Zooming closer than the finest stored price step rebuilds it |
| Zooming out on a million bars | Stored groups of candles add about 45 MB to the bars’ own 58 MB |
| Growing to ten million bars | Occasional slow additions as the program reserves blocks and cleans up memory. Worst seen was 17 ms natively, down from 172 ms, and 81 ms in Node |

Reading a number from blocks takes an extra lookup. In an earlier test, dragging ten
indicator lines over a million bars took 0.28 ms for the middle frame, compared with
0.18 ms in flat arrays. Reading whole blocks and skipping to group edges cut a line
chart zoom test from 1.76 to 1.01 ms and ten lines from 0.44 to 0.29 ms. Zooming can
reuse stored groups, but may need to recalculate a width it no longer has.

[How to repeat the timings](performance.md). The Lightweight Charts comparison used
one Chromium browser on one M4 Pro. We haven’t repeated it in Safari, Firefox or on
a 60 Hz screen. We don’t measure time on the graphics card directly or automatically
compare screenshots for visual changes.
