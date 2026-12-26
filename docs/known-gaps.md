[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# Known gaps

What's missing or approximate, so nothing here oversells itself.

- Adding an indicator computes it over all the bars in one go: up to ~70 ms per
  indicator for 1M bars in the browser, a visible hitch. It could be spread over
  idle time.
- Indicator settings are fixed at creation; to change a period, remove the
  indicator and add it again. There's no settings UI yet.
- Pane sizes aren't saved, and panes can't be reordered or moved to another pane.
- Recursive indicators (EMA, RSI, MACD) keep old values once they're within
  1e-10 of what a recompute from the new first bar gives, so after a backfill
  they can differ from a full recompute by about that much.
- Chart feeds have no symbol search UI, no error or retry handling, and no
  exchange-session awareness. `md` has a reconnecting `Session` and `cal` has
  exchange calendars, but the chart doesn't use either yet.
- The baseline level sits at 50% of the pane and can't be dragged yet. Line
  styles have no crosshair dot on the close.
- Drawings have one style: no colours, widths, text or alerts yet. There is no
  undo. Text and measuring tools are still to come. Drawings live on the price
  pane only.
- Indicator panes always autoscale on a regular scale (no log or percent there),
  and indexed-to-100 has no corner button (API only).
- Merged candle levels add ~45 MB per million bars, on top of the bars' own ~58 MB.
- The comparison with Lightweight Charts runs in one browser (Chromium) on one
  machine. There's no Safari or Firefox run, and none on a 60 Hz display.
- The chart has no session shading or holiday knowledge. Its bar axis closes
  whatever gaps the bar times have.
- The chart shows UTC only.
- Multi-chart layouts are fixed grids: the splits between charts can't be
  dragged, and there's no layout or linking toolbar (both are API only). A
  linked crosshair shows the time only, not the hovered chart's price.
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
- Renko, line break, Kagi and P&F are kept for compatibility and get fixes
  only ([scope](scope.md)). They build from closes, and history in front
  rebuilds all bricks (O(n)).
- Custom studies (`Kernel` plus `Indicator.Custom`) and tracks are OCaml
  and Bonsai only: there's no JavaScript API for them yet. Tracks have one
  pane each, fixed dot sizes, no filled band between two lines, and are
  hidden while a brick style is shown. A point after the last bar's
  interval waits for its bar, and a live point boxes two floats (4 words). `Kernel.highest` and `lowest` fall to O(p) a bar on a
  strictly falling (or rising) input.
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
- In Bonsai, a tool armed from a button takes effect at Bonsai's next
  frame, so a chart click in the same few milliseconds isn't a drawing
  click yet. Switching tools mid-placement drops the half-placed drawing.
