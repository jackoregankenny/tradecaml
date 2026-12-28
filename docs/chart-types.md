[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# Choose a chart

Use candles to see how prices moved, a line to follow the last price, or a volume
profile to see where most trading took place. All 21 styles use the same price bars.
For a footprint, add individual trades. For a heatmap, add the order book.

Call `Chart.set_chart_style chart Heikin_ashi` in OCaml or
`chart.setStyle("heikin-ashi")` in JavaScript. [Start a chart](api.md).

| To see | Try |
|---|---|
| The first, highest, lowest and last price in each bar | [Candles and bars](#bar-styles) |
| The split between buys and sells at each price | [Footprint](#footprint) |
| Orders waiting at each price over time | [Liquidity heatmap](#liquidity-heatmap) |
| How much traded or how long prices stayed in a range | [Session volume profile and TPO](#session-volume-profile-and-tpo) |
| The busiest prices in the part you’re looking at | [Visible-range volume profile](#visible-range-volume-profile) |
| Moves big enough to cross a threshold | [Renko, line break, Kagi and point & figure](#renko-line-break-kagi-point--figure) |

## The bar axis

Each bar gets one space across the chart. Missing times take no space, so Friday can
sit next to Monday. Dates still follow the calendar. The first day label after the
weekend shows Monday’s date.

The chart opens on the last 150 bars. Change that with `?visible_bars`. Double-click
or press Home to go back there. Fit shows everything.

## Bar styles

The open and close are the first and last prices. The high and low are the highest
and lowest. Volume is the amount traded.

| Style for `setStyle` | What you see |
|---|---|
| `candles` | A body between open and close, with thin lines out to the high and low |
| `hollow` | Hollow when the close is above the open. Colour compares this close with the previous one |
| `volume-candles` | Width shows volume, from a fifth of the usual width for the quietest visible bar to all of it for the busiest |
| `heikin-ashi` | Candles made from averaged prices to smooth out changes |
| `bars` | A high-to-low line with marks for open and close, often called OHLC |
| `high-low` | A body covering the whole range |
| `columns` | Columns from the bottom to the close, coloured against the previous close |
| `line` | A line joining closes |
| `line-markers` | A dot on each close once there’s room to tell them apart |
| `step-line` | Each close stays flat until the next bar |
| `area` | A filled line of closes |
| `hlc-area` | The up colour from high to close and down colour from close to low. The fills meet under the close line |
| `baseline` | The close line filled towards the middle of the price panel from both sides |

Line, area and baseline fit the scale to the closes. When many bars share the same
space they group points the same way as candles. Heikin Ashi recalculates one bar per
live update. Tests compare it with a fresh calculation after random trades, edits and
bars added at either end.

## Indicators and panes

An indicator is a calculation based on the bars. A pane is a strip of the chart with
its own scale and labels. These work on every style of candle chart, including the line
style. A separate `lineChart` doesn’t take indicators.

| Indicator | What it shows | Where |
|---|---|---|
| SMA | A simple moving average of recent closes | Over the price |
| EMA | An average that favours recent closes, starting with an SMA | Over the price |
| Bollinger bands | Distance from an average using population standard deviation, a measure of spread | Over the price |
| VWAP | Average price weighted by volume, starting again each UTC day | Over the price |
| RSI | How recent gains compare with losses, using Wilder’s way of smoothing them | Below volume, fixed from 0 to 100 with 30 to 70 shaded |
| MACD | The difference between two moving averages and how it changes | Below volume in its own pane |

These follow TradingView’s defaults. The price scale expands to fit lines drawn over it.
Panes share times and a crosshair. Each has a legend and fits its own scale unless fixed.
Drag the line between panes to resize them. [Make your own indicator](../src/ta/README.md#make-your-own)
from the same parts. [Why the built-in list is short](scope.md).

## Price scales

| Mode | What equal steps mean |
|---|---|
| Regular | Equal price changes |
| Logarithmic | Equal percentage changes |
| Percent | Percentage gained or lost since the first visible bar’s close |
| Indexed to 100 | The first visible bar’s close counts as 100. A 5% rise reads 105 |

The last two need that close to be above zero. They change labels as you drag. Only log
changes the shape. Use `%` and `log` below the price axis and `A` to fit the scale
automatically. Use `Chart.set_scale` or `chart.setScale("log")` in code. Indexed mode
(`"indexed"`) is available only in code.

Log mode takes the natural log when drawing prices, including lines over them. Stored
groups keep their original values. Tests check points and rectangles against the same
data converted to logs first and drawn on a regular scale.

## Footprint

<img src="img/footprint.png" alt="Footprint chart: bid and ask volume per price row" width="100%">

Use `setStyle("footprint")` and zoom in to at least 52 pixels per bar. Below that
you’ll see ordinary candles. Each thin candle has rows of prices beside it.

| Look at | What it means |
|---|---|
| Left number | Sellers took the bid, the price buyers offered |
| Right number | Buyers took the ask, the price sellers wanted |
| Shading | Delta, the right amount minus the left, relative to the biggest difference in that bar |
| Outline | The busiest row, called the point of control (POC) |
| Number underneath | Delta for the whole bar |
| Bold right number | At least three times the left amount one row below |
| Bold left number | At least three times the right amount one row above |

The comparison uses at least one unit for the other row. A tick here is one price step.
You can [choose it](api.md#trades-and-orders). Otherwise it’s about a fourteenth of
how far recent bars moved. Rows combine 1, 2, 5, 10 and more ticks to stay at least
15 pixels tall. A bar keeps up to 65,536 rows. One that travels further keeps its prices
in pairs, then in fours, and so on.

A bar tells you how much traded. It can’t tell you who bought at which price.
[Give the chart the individual trades](api.md#trades-and-orders). Each trade counts
at its own price, even when several arrive before the next picture. A bar without
trades stays an ordinary candle. If you have only part of the trades, the rows show
only that part.

A trade belongs to the bar that started at or just before its time. Trades before the
first bar wait for older bars. When the feed leaves out the side, a rise from the
previous trade counts as a buy and a fall as a sale. The same price keeps the previous
side. The first guess is a buy.

The picture uses made-up trades from [Gen](../src/market/gen.mli).

## Liquidity heatmap

<img src="img/heatmap.png" alt="Liquidity heatmap" width="100%">

Use `setStyle("heatmap")` and [give the chart snapshots](api.md#trades-and-orders)
of the orders waiting at each price. The line follows the closing price. Each column
covers one bar. Without a snapshot the column is blank.

A bright band means a lot was waiting at that price. If you saw 20 lots and then 5,
the column keeps 20 and the bar beside the price axis shows 5. If the order disappears,
the bar beside the axis goes away. When you zoom out, groups of 2, 4, 8 and more bars
also keep the largest amount at each price.

Zoom in to see up to two bubbles per column. They mark the biggest trades you supplied,
green for buys and red for sells. The picture uses made-up orders and trades from
[Gen](../src/market/gen.mli).

[Book](../src/market/book.mli) keeps the latest 50,000 bars. Each price takes one byte
per bar. Zero means empty. Each doubling in size adds four steps, so even very large
orders fit.

A few orders in a real book are enormous. On 30 December 2019 Apple had one for about
39,000 shares, when half the prices nearby had about 100 or fewer. If that one set the
scale, everything else would be nearly black. So the brightest colour stands for the
amount that 99% of the prices in a column stay at or under, and anything bigger looks
the same. If most prices hold much the same amount, that would light them all up. So
the brightest colour is also at least 8 times the middle amount, unless nothing is
that big. The column on screen with the highest scale sets it for the rest. Colours
follow the square root of each amount’s share, so smaller orders still show up.

WebGPU keeps 2,048 columns on the graphics card and sends only new or changed ones.
Canvas 2D stretches a small image with one pixel per visible cell over the chart.

## Session volume profile and TPO

<table><tr><td><img src="img/svp.png" alt="Session volume profile"></td><td><img src="img/tpo.png" alt="TPO"></td></tr></table>

Use `setStyle("svp")` to see how much traded at each price, or `setStyle("tpo")` to
see how many periods reached it. A session here is a block of time in UTC. The chart
chooses it from the average time between bars.

| Average spacing | Session | One TPO block |
|---|---|---|
| Under 3 hours | Day | 30 minutes |
| 3 hours to under 2 days | Week starting Monday | Day |
| 2 days or more | Four weeks | Week |

**Session volume profile (SVP)** draws a sideways chart behind the candles, half a
session wide. Cool colours show volume on rising bars and warm colours on falling
bars. Brighter means busier.

**Time price opportunity (TPO)** replaces candles with blocks. Each period adds a
block to every price row between its low and high. Read left to right, from early blue
through violet to late pink. Zoom out too far for blocks and candles return.

Both mark the busiest row and highlight the area around it containing 70% or more of
the total. A faint line separates sessions. If a session starts off screen its profile
stays at the edge. WebGPU blends three colours from `Theme.ramp`. Canvas uses 32 steps.

The chart reuses finished profiles and updates the current one. TPO reads the highs
and lows already stored for each period. Tests check UTC day boundaries, volume against
a fresh count at each price and TPO against counting periods one by one.

## Visible-range volume profile

Show the busiest prices across all the bars on screen. Call `Chart.set_volume_profile`
or `setVolumeProfile(true)`, or use the demo’s Indicators menu or `?ind=vp`.

Bars grow left from the price axis. Each candle’s volume spreads evenly between its low
and high, so this is an estimate. Rising and falling bars’ amounts sit side by side.
A thin line marks the busiest price across the chart. The stronger shading marks the
value area, the rows around that price holding at least 70% of volume.

Rows are about five pixels high. Price steps follow 1, 2, 5 and multiples of ten so
rows stay put as you drag. A small move usually counts only the bars entering or leaving the
view, and a live update usually counts one. A big move, a new price step or an edit to an
older bar can mean counting them all again. Tests compare with a fresh count after random drags,
zooms, trades and bars added at either end. They check the busiest row and the 70% rule.

## Renko, line break, Kagi, point & figure

<table><tr><td><img src="img/renko.png" alt="Renko"></td><td><img src="img/kagi.png" alt="Kagi"></td></tr><tr><td><img src="img/line-break.png" alt="Line break"></td><td><img src="img/point-figure.png" alt="Point and figure"></td></tr></table>

These four turn closing prices into new bars, called bricks. A price move starts a
brick. Time alone won’t start one. The chart uses bricks for the horizontal axis,
volume, indicators, automatic scales and drawings. We keep these for TradingView
compatibility and [only fix bugs](scope.md).

| Style | When the chart changes |
|---|---|
| `renko` | One brick per box of price movement. It takes two boxes to reverse |
| `line-break` | A close past the last line’s end starts a line. To reverse it must pass the furthest point of the last three lines |
| `kagi` | The line follows the price until it moves back by the chosen amount. Above the previous peak (shoulder) it turns thick in the up colour (yang). Below the previous low (waist) it turns thin in the down colour (yin) |
| `point-figure` | Rising prices add X boxes and falling prices add O boxes. Three boxes reverse the direction. Tiny boxes become solid columns |

A box is a set price move. Its size comes from the average true range, how far the price
moves per bar including gaps, over up to 50 bars. Renko rounds that amount, point &
figure rounds half and Kagi rounds twice the amount for a reversal. Fix it yourself
with `Bricks.create ~box`.

The feed and your code change the original bars. Renko, Kagi and point & figure read
the current price each frame. Once a brick forms live it stays. Line break waits for a
bar to close. Near the first brick the chart asks for older bars. Adding them rebuilds
all bricks and keeps your distance from the end. Tests check each rule and compare
adding one bar at a time with building everything together.

## Speed

Run `scripts/bench.sh bench 1000000` for the native tests. See [the timings and browser
setup](performance.md). Times below are milliseconds. The median is the middle frame.
99% finish within the p99 time.

| Chart | Work | Time |
|---|---|---|
| Heatmap, native on M4 Pro | Record 200 prices across 1,024 rows, median and p99 | 0.005 ms and 0.006 ms |
| Heatmap, native on M4 Pro | Record the same, then find the brightest colour for 2,000 columns | 0.014 ms and 0.017 ms |
| Heatmap, native on M4 Pro | Record 50,000 such snapshots, then build 14 levels of groups | 265.7 ms and 94.3 ms |
| Footprint, native on M4 Pro | Add 100 trades one by one to the same bar, median and p99 | 0.003 ms and 0.0063 ms |
| Session profiles, native | One million one-minute bars, median per frame | SVP 0.002 ms, TPO 0.039 ms, about two words of new memory |
| Visible-range profile, native | One million bars in view, median | Drag 0.049 ms, zoom 0.137 ms |
| Visible-range profile, browser | One million bars in view, p99 | Drag 0.8 ms, zoom 1.7 ms |

The ordinary candle drawing calculations need no new memory per frame.
