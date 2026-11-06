[← all libraries](../../README.md#libraries)

# `engine` · `tradecaml.engine`

The chart engine: everything between data and pixels, with no browser in sight.

| Module | What it is |
|---|---|
| [`Model`](model.mli) | View, autoscale, pan/zoom and following live data. |
| [`Candles`](candles.mli) | Candle and volume rectangles, merged ×2, ×4, ×8… when zoomed out, with cached levels. |
| [`Histogram`](histogram.mli) | Indicator histograms (MACD) as rectangles. |
| [`Profile`](profile.mli) | Visible-range volume profile, with POC and 70% value area. It follows the view incrementally. |
| [`Sessions`](sessions.mli) | Session volume profile (SVP) and TPO per UTC day, week or block. |
| [`Bricks`](bricks.mli) | Renko, line break, Kagi and point & figure: a state machine per chart type, fed one price at a time. |
| [`Style`](style.mli) | Bar styles, Heikin-Ashi and close series kept in step incrementally. |
| [`Drawing`](drawing.mli) | Trend lines, rays, levels, rectangles and Fibonacci: geometry, hit-testing, snapping and serialisation. |
| [`Track`](track.mli) | Your own timestamped points (fills, inventory, P&L) placed inside the bar whose interval holds each time, as a line, step line or buy/sell dots. Append-only, so a live point is one append. |
| [`Feed`](feed.mli) | Data feeds and sessions: paging history, live trades, symbol and interval switching. It's headless and tested. |
| `Theme`, [`Stats`](stats.mli) | Colours; frame-time statistics. |

## OxCaml here

- `Model.update_with`, `Candles.compute`, `Histogram.compute`, `Profile.compute` and the `Style` per-tick paths are `[@zero_alloc]`.
- `Model.visible_range` returns an unboxed tuple `#(int * int)`, so the hottest query in the engine allocates nothing.

## Interview topics it exercises

State machines (bricks, sessions); incremental view maintenance; value-area computation; caching keyed by stable positions; designing a testable core with no UI dependency.
