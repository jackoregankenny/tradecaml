[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# Roadmap

tradecaml today is one very good chart and a matching engine. The goal is a
set of libraries a desk can build its own tools from, up to and including a
Bloomberg- or Godel-style terminal: charts, sparklines, tables, order-book
ladders, tapes and heatmaps on one page, linked, fed by real data.

The terminal is a collection of premade tools, not one fixed application.
Each tool (watchlist, chart, ladder, tape, heatmap, positions…) is a
component a user pulls in on its own or arranges with the others. Every
tool is available on two targets:

- **the browser**, as [Bonsai](../bonsai/README.md) components (and from
  JavaScript);
- **a real terminal**, as `Bonsai_term` components, for use over SSH next
  to a strategy's logs.

By the rule in [scope](scope.md), we ship only what a user couldn't easily build
from the rest. The widgets, the data model and the means to link and arrange them
are fundamentals. The premade tools below are examples written against the public
API, to copy and change. One reference terminal per target proves they fit
together.

| # | Phase | Ships | Depends on |
|---|---|---|---|
| 0 | [Foundations](#phase-0-foundations) | CI, opam packages, time and instrument types | |
| 1 | [Market data model](#phase-1-market-data-model-md) (`md`) | Trades with side, an L2 book, quotes, a feed interface with errors | 0 |
| 2 | [Widget kit](#phase-2-widget-kit-ui) (`ui`) | A shared surface, then sparkline, data table, ladder, matrix, text, inputs, keymap and command palette, each for browser and TTY | 0, ladder needs 1 |
| 3 | [Microstructure studies and time](#phase-3-microstructure-studies-and-time) | CVD, anchored VWAP, imbalance, spread, markouts, calendars | 1 |
| 4 | [Tools, workspace and reference terminals](#phase-4-tools-workspace-and-reference-terminals) | Premade tools in Bonsai and `Bonsai_term` (including news), linking, tiling, replay, the registry and blocks | 2, 3 |
| 5 | [`feed`, `sim`, `vol`](#phase-5-feed-sim-vol) | Decoders, simulator, options | 1; views need 2 |

Phases 1 and 2 can run side by side. Phase 5's native libraries can start
any time after phase 1 fixes the data types.

## Rules that apply to every phase

- **Hot paths are `[@zero_alloc]`**, growth lives in a few
  `[@zero_alloc assume]` slow paths, and each library publishes a benchmark.
- **Anything that links into the browser bundle obeys the bundle guard** in
  [`scripts/bundle.sh`](../scripts/bundle.sh): no Printf, no polymorphic
  compare. Each new widget gets a size budget.
- **js_of_ocaml ints are 32 bits.** A library that runs in the browser must
  not put nanoseconds, large ids or notional values in an `int`. Prices in
  ticks and sizes in lots fit; exchange timestamps and order ids do not.
- **Source-agnostic.** Libraries take data through small interfaces. Binance,
  Nasdaq samples and the generators stay in `demo/`, `test/` and `bench/`.
- **Three layers per widget.** A headless model and geometry in `engine`
  (native, tested, no renderer), then a thin browser renderer and a thin
  TTY renderer over it. Sorting, virtualising, dirty tracking and flash
  timing live in the headless layer, so the two targets cannot drift.
- **One frame loop per page.** Every widget draws on demand through a shared
  scheduler. An idle page costs nothing.

## Phase 0: Foundations

Small, and everything later leans on it.

**CI.** There is none today, so the zero-alloc check and the bundle guard run
only when someone runs the scripts. One workflow, with the `.oxcaml` switch
cached:

1. `scripts/build.sh` in release (this is what checks `[@zero_alloc]`).
2. `dune test`, with the real-data checks skipping as they do now.
3. `scripts/bundle.sh`, failing on the guard or on a gzip size over budget.
4. A short benchmark smoke run that fails on a large regression against
   numbers stored in the repo.

**Packaging.** Turn on `generate_opam_files` and split into `tradecaml`
(headless: no JavaScript dependencies), `tradecaml-web`,
`tradecaml-bonsai` and `tradecaml-term`, so a native user of `lob` or `ta`
installs no browser toolchain and a TTY user installs no js_of_ocaml.

**Time.** Two representations, each where it fits:

- Display and anything in the bundle: `float` seconds, as now. At today's
  epoch a float resolves about 240 ns, which is finer than a pixel will
  ever show.
- Native `feed` and `sim`: `int` nanoseconds since the epoch (OCaml's 63-bit
  int lasts until 2116). These never link into the bundle.
- Ordering within the same timestamp comes from a sequence number, not from
  time. `md` events carry one.

**Instrument.** The bridge between the chart's float prices and `lob`'s
integer ticks:

```ocaml
type t = {
  symbol : string;
  tick : float;        (* price per tick *)
  lot : float;         (* size per lot *)
  decimals : int;      (* for labels; from tick when omitted *)
  currency : string;
  calendar : Calendar.t option;   (* phase 3 *)
}
val to_ticks : t -> float -> int   (* round to nearest *)
val of_ticks : t -> int -> float
```

**Housekeeping.** Lead the README with the library suite, not "a charting
engine"; fix the test-count badge and the note that demo data is synthetic
(the gallery is live Binance).

Done when: CI is green on main and required for merges, and `opam install
tradecaml` works from a pin without pulling js_of_ocaml.

## Phase 1: Market data model (`md`)

Today the only data shape is bars. `Feed.live.trade` has no aggressor side,
the heatmap's depth and the footprint's history are synthesised, and
[`lob`](../src/lob/lob.mli) is a matching engine, not a book you fill from a
feed. This phase adds the three shapes everything else reads.

**`Trades`.** A columnar tape, built on `Column` like `Bars`:

```ocaml
type t : mutable_data
type side = Buy | Sell | Unknown        (* the aggressor *)
val append : t -> time:float -> price:float -> size:float -> side:side -> unit
val length : t -> int
val lower_bound : t -> float# -> int    (* first trade at or after a time *)
val time : t -> int -> float            (* and price, size, side *)
val prepend : t -> t -> unit            (* history in front, as Bars *)
```

`Footprint` gains `record : t -> Trades.t -> from:int -> unit` and uses the
real side; the tick rule stays as the fallback for `Unknown`. Its OHLC
synthesis moves behind an explicit `synthetic` call so real and made-up
footprints can't be confused.

**`Depth`.** A level-2 book: size at each price, both sides.

```ocaml
type t : mutable_data
val create : Instrument.t -> t
val set : t -> side:side -> price:int -> size:int -> unit   (* 0 removes *)
val clear : t -> unit                    (* before applying a snapshot *)
val best_bid : t -> int
val best_ask : t -> int
val size : t -> side -> int -> int       (* at a price *)
val level : t -> side -> int -> int      (* price of the k-th best *)
val cum : t -> side -> int -> int        (* size through k levels *)
val imbalance : t -> levels:int -> float (* (bid - ask) / (bid + ask) *)
val microprice : t -> float
val version : t -> int
val dirty : t -> int * int               (* price range changed since [clean] *)
val clean : t -> unit
```

Implementation: two flat int arrays indexed by `price - base`, covering a
window around the mid, regrown (the assumed slow path) when price leaves it.
Updates are O(1), the best price is found by a short scan from the old one,
and a ladder reads consecutive memory. The `dirty` range is what lets a
ladder repaint three rows instead of sixty. Target: under 20 ns an update,
zero words allocated.

`Lob` stays the L3 engine. `Depth.of_lob` and an incremental `Lob` →
`Depth` sync connect them, so `sim` output draws on the same widgets.

**`Book` (heatmap) from real depth.** Keep the byte-per-row column store and
its merged levels, but feed it by `Book.record : t -> Depth.t -> time:float
-> unit`. Columns become time buckets (configurable, down to 100 ms), not
bars, which removes the "columns are per bar" gap. The synthetic generator
moves to `Gen`.

**Feed, second version.** The current record becomes one capability of a
wider interface. Sketch:

```ocaml
type status = Connecting | Live | Stale of float | Failed of string

type sink = {
  trade : seq:int -> time:float -> price:float -> size:float -> side:side -> unit;
  bar : time:float -> open_:float -> ... -> unit;
  depth_snapshot : seq:int -> (side -> price:float -> size:float -> unit) -> unit;
  depth_delta : seq:int -> side:side -> price:float -> size:float -> unit;
  quote : bid:float -> bid_size:float -> ask:float -> ask_size:float -> unit;
  status : status -> unit;
}

type t = {
  search : string -> (Instrument.t list -> unit) -> unit;
  bars : ...;                                  (* history, as today *)
  trades : symbol:string -> before:float -> count:int -> (Trades.t -> unit) -> unit;
  subscribe : symbol:string -> channels:channel list -> sink -> (unit -> unit);
  watch : symbols:string array -> (int -> quote -> unit) -> (unit -> unit);
}
```

- `watch` is one subscription for many symbols: what a watchlist table
  needs. Opening a `subscribe` per row does not scale.
- A session owns gap handling: a delta whose `seq` skips marks the book
  stale and asks for a snapshot. That logic is shared and tested headless.
- Reconnect with backoff is a helper that takes the same injected `defer`
  and `every` timers `Feed.synthetic` already uses, so it runs in tests.
- The old `Feed.t` stays as a thin adapter; the TradingView datafeed shim
  keeps working.

**Demo.** `demo/binance.ml` adds the depth stream and its REST snapshot. The
gallery's heatmap and footprint then show real data, closing two entries in
[known gaps](known-gaps.md).

Done when: property tests cover `Depth` against a naive map model and the
gap-and-resnapshot state machine; the Nasdaq sample check builds a `Depth`
through `Lob`; the gallery shows a real heatmap.

## Phase 2: Widget kit (`ui`)

### Extract the surface

[`chart.ml`](../src/web/chart.ml) is 2,349 lines in one recursive chain.
What a second widget would need is locked inside it. Pull these out, with no
change in behaviour:

| Module | Taken from the chart | Used by |
|---|---|---|
| `Frame` | on-demand `requestAnimationFrame`, drivers, dirty flags | every widget, one loop per page |
| `Surface` | root element, stacked canvases (bg, series, ui), DPR, resize | every widget |
| `Paint` | the per-theme `style` record: colours, fonts, dashes built once | every widget |
| `Text` | the measure cache in `C2d`, Printf-free number formatting | table, ladder, axes |
| `Pointer` | drag state machine, wheel, keyboard focus | every widget |
| `Gpu.shared` | one WebGPU device per page, one context per canvas | chart, heatmap, matrix |
| `Pane` | a rect with its own y scale, ticks and labels | chart |

`Chart` becomes a `Surface` holding `Pane`s. Target: under about 1,200
lines, and every number in [performance](performance.md) unchanged.

Two things make a page of thirty widgets work:

- **One GPU device.** Browsers limit devices and contexts. Small widgets
  (sparklines, tables, ladders) use Canvas 2D only; WebGPU is for charts and
  heatmaps, all on the shared device.
- **One scheduler.** `Frame` keeps a list of dirty surfaces and draws them
  in a single animation callback, with a time budget so a burst of updates
  degrades the least visible widgets first.

This refactor is also the moment to add the first visual regression tests:
screenshots of fixed data at a fixed size, compared in CI.

### Widgets

Each has a headless model and geometry in `engine` (testable natively, like
`Candles` and `Lod`), a thin drawing layer in `web`, and a thin drawing
layer in `term` (below).

**`Spark`.** A sparkline: `Lod.compute` into the cell's width, no axes.

```ocaml
val draw : C2d.t -> View.rect -> Series.t -> ?from:int -> style -> unit
(* style: line | area | baseline of float | bars | win_loss; last-value dot *)
```

It draws into any rect, so a table cell and a standalone widget share it.
Target: 500 sparklines of 1,000 points each repaint inside one 8 ms frame.

**`Table`.** The workhorse of a terminal: watchlists, positions, orders,
fills, time and sales, option chains.

- **Model.** Pull, by column: the user owns `Column.t`s and string arrays;
  the table asks for row *i*. No row objects, so 100k rows cost nothing
  until they are visible.
- **Column kinds.** `Text`, `Number` (decimals, thousands), `Price` (from the
  instrument's tick), `Change` (signed, coloured), `Bar` (an inline
  magnitude bar), `Spark`, and `Custom` with a draw callback.
- **Drawing.** Canvas, virtualised: only visible rows. A per-row version
  marks dirty rows; a tick that changes one cell repaints one row.
- **Flash on change.** Up or down tint that fades over about 400 ms, driven
  by `Frame`, stored as a timestamp per cell in a column.
- **Interaction.** Sort by a column (a permutation array, stable, re-sorted
  incrementally for a single changed key), sticky header and first column,
  column resize and reorder, keyboard row selection, row and cell callbacks.
- **Grouping.** One level of collapsible groups with subtotal rows, which
  covers positions by book or options by expiry.

Target: 10,000 rows with 1,000 cell updates a second at 120 fps.

**`Datatable`.** `Table` draws rows; `Datatable` is the headless view state
on top that makes it a tool for any tabular data, not only quotes. It is
the component most of a terminal is made of, so it gets the most care.

```ocaml
type t                                   (* a view over a row source *)
val create : schema -> source -> t
val set_filter : t -> col:int -> pred -> unit   (* =, <, range, one-of, contains *)
val set_search : t -> string -> unit            (* quick filter over text columns *)
val set_sort : t -> (int * dir) list -> unit    (* multi-column, stable *)
val set_group : t -> int list -> agg array -> unit
val rows : t -> int                      (* visible rows after filter and group *)
val row : t -> int -> int                (* visible row -> source row, or a group header *)
val view : t -> saved                    (* columns, widths, order, pins, filter, sort *)
val restore : t -> saved -> unit
```

- **Row sources.** In-memory columns; an append-only log (tape, fills,
  logs, news) with newest-first and follow-tail modes; and a windowed
  source that asks for rows *i..j* asynchronously, for tables too big to
  hold.
- **Incremental.** An appended or changed row is placed by the current
  filter and sort without re-running either. Filters scan columns directly
  and allocate nothing.
- **Aggregates.** Sum, mean, weighted mean, min, max, count and last per
  group, updated incrementally; a totals row.
- **Columns.** Pin left or right, show and hide, reorder, auto-fit width,
  per-column formatting and conditional colour (thresholds, heat).
- **Selection and export.** Row and cell-range selection, copy as TSV, CSV
  export, a row-detail expander.
- **Saved views.** A named set of columns, filters and sorts, stored in the
  workspace.

Because it is headless, the browser and TTY tables share every one of
these, and it is tested natively against a naive reference (filter, then
sort, then group a list).

**`Ladder`.** The order book as a price ladder, read from `Depth`:

- A row per tick (or per *n* merged ticks), centred on the mid with a
  recentre control; bid and ask size bars, optional cumulative size.
- Last trade and traded-volume-at-price columns from `Trades`.
- The user's own resting orders and fills as marks per price, from a small
  `price → qty` interface, so `sim` and live trading look the same.
- Repaints only `Depth.dirty` rows.
- A click reports price and side. Order entry is the user's.

**`Matrix`.** A rows × columns grid of floats on a colour ramp with labels
and hover: correlation matrices, parameter sweeps (which
[scope](scope.md) asks for), markout tables, and later the vol surface. It
reuses the heatmap's ramp and texture path.

**Scatter and histogram panes** on the chart, for markout curves and
latency histograms. Both are in scope already.

**`Curve`.** A chart whose x axis is a tenor or a strike, not time: futures
and yield curves, smiles, open interest by strike. It reuses `Pane`, `Ticks`
and the line and column drawing with a categorical or numeric x.

**`Text`.** Wrapped, scrollable text with styled spans and clickable ranges:
the reader pane for news, order and fill details, logs. Line breaking is
headless (it takes a measure function: pixels in the browser, cell widths
in the TTY), virtualised by line, with find-in-text. It renders plain text
and a small set of spans (bold, link, symbol, quote). It never renders
HTML; a source that sends HTML is reduced to text by its adapter.

**Small parts.** A quote tile (bid and ask with the big figure emphasised,
flash, staleness tint); a limit gauge (a bullet bar for a value against its
limit); a session clock with countdowns to open and close; a feed status
and latency badge; price formats beyond decimals (32nds, pips, size
abbreviations) in `Scale.Text`.

### Inputs

A terminal is unusable without them, and trading inputs have rules general
UI kits don't know. Each is a headless state machine (text, caret,
validation, stepping) with a browser and a TTY view.

- **Price input.** Steps by the instrument's tick, snaps on blur, accepts
  the instrument's format (decimals, 32nds), arrow and page keys step by 1
  and 10 ticks, and it can be set by a click on a ladder or chart through
  the link group.
- **Quantity input.** Steps by lot, accepts `5k` and `1.5m`, clamps to a
  maximum the caller supplies.
- **Symbol picker.** Completion through `Feed.search`, recent symbols, the
  instrument's description beside each match.
- **Side toggle, time-in-force and order-type selects.**
- **Order ticket.** The above composed. It validates and emits an intent
  value; it never sends anything. A confirm step and a kill-switch button
  with a hold-to-confirm are separate parts.
- **Generic fields.** Text, number, select, checkbox, date and time range,
  for settings panels and table filters.

### Keys and commands

Two small headless libraries, usable without any other part of tradecaml.

**`Keymap`.**

```ocaml
type chord                                  (* e.g. Mod-k, g then c, F8 *)
val parse : string -> chord option
type 'a t                                   (* bindings to actions of type 'a *)
val bind : 'a t -> ?scope:string -> chord -> 'a -> unit
val feed : 'a t -> scope:string list -> key -> 'a result   (* Fired | Pending | Unbound *)
val conflicts : 'a t -> (chord * string) list
val to_string : 'a t -> string              (* user overrides, saved *)
```

- Multi-key sequences with a timeout, scopes that follow focus (a ladder's
  keys win over the workspace's while it has focus), and `Mod` meaning Cmd
  on macOS and Ctrl elsewhere.
- One table of bindings drives the browser and the TTY, where some chords
  can't be read; `conflicts` and an "unreachable in this target" check
  report those.
- A generated cheat-sheet overlay lists what is bound in the current scope.

**`Command`.**

```ocaml
type arg = Symbol | Interval | Int | Float | Choice of string array | Text
type t = { name : string; title : string; args : arg list; keys : chord list;
           run : value list -> unit }
val register : registry -> t -> unit
val complete : registry -> string -> candidate array   (* fuzzy, ranked *)
```

- **Command palette (Cmd-K).** A fuzzy matcher over command titles, symbols
  and saved views, ranked by match quality then recency, showing each
  command's shortcut. The matcher is a core: allocation-free scoring over a
  string table, fast enough to run on every keystroke over 100k symbols.
- **Command line.** The same registry typed Bloomberg-style: `BTCUSDT chart
  5m`, `ladder`, `split right`. Arguments complete by their kind.
- Tools register their own commands when mounted, so the palette always
  reflects what is on screen.

**Built from the kit, shipped as examples, not widgets:** time and sales (a
`Table` over `Trades`), a cumulative depth curve (a step area over
`Depth.cum`), a market-depth-by-order view, a news or text list.

### The TTY renderer (`term`)

The same widgets drawn into a grid of character cells. The headless layer
is asked for geometry in cells instead of pixels; nothing else changes.

| Widget | In a terminal |
|---|---|
| `Table` | One row per line; the same column kinds, sort, selection and flash (as a background colour that fades in steps). `Bar` cells use eighth-block characters. |
| `Ladder` | One price per line, size bars in eighth blocks, own orders as marks. |
| `Spark` | Block characters (8 levels per cell) or braille (2 × 4 dots per cell) through the same `Lod` output. |
| `Matrix`, heatmap | A cell per value on a 24-bit colour ramp; half blocks double the vertical resolution. |
| Chart | Candles from half blocks and box-drawing wicks, lines in braille, with `Ticks` for the axes. Where the terminal has a graphics protocol (Kitty, Sixel), the pixel renderer's output can be sent instead. |

- `term` produces a plain cell buffer (character, foreground, background per
  cell) with a dirty region. `Bonsai_term` components wrap it; anything
  else that can print cells can use it too.
- It is native OCaml, so ints are 63 bits and `feed`, `sim` and `lob` link
  straight in: a strategy and its monitoring tools in one process.
- Tests are snapshots of the cell buffer as text, which are cheap, exact
  and readable in a diff. They double as tests of the headless layer.
- Colour falls back from 24-bit to 256 to 16 by the terminal's capability.

Done when: the gallery has a watchlist table with sparklines, a ladder and a
tape on live data, and the page holds 120 fps with all of them updating; and
the same table, ladder and sparkline render from the same models into a
cell buffer with snapshot tests.

## Phase 3: Microstructure studies and time

With trades and depth available, most of the views in
[scope](scope.md) are short compositions. We ship the ones a desk uses as
they are, each as a few kernels:

| Study | Built from |
|---|---|
| Cumulative volume delta | `Kernel.cumsum` over signed trade size per bar |
| Anchored VWAP | a running-sum kernel with an anchor index; the session VWAP becomes one case of it |
| Book imbalance, spread, depth within *n* bps, microprice | `Depth` sampled into a series each time bucket |
| Realised volatility | `Kernel.stdev` over log returns, annualised by the calendar |
| Spread or ratio of two instruments | an as-of join, then arithmetic |
| Markouts | fills joined to mid at +1 s, +10 s, +1 min, averaged by side; drawn as a curve and a `Matrix` |
| Inventory, P&L, fill rate | `Track`s, as the market-maker demo does now |

New cores this needs:

- **`Kernel.asof`**: for each time in one column, the index of the last
  value at or before it in another. Two-pointer, O(n + m), allocation-free.
  It underlies markouts, two-instrument studies and joining tracks to bars.
- **A sampler**: turn an event stream (depth changes) into a regular series
  per time bucket with last, min, max and time-weighted mean.
- **Time-bucket x axis** for sub-bar data, alongside the bar-index axis.
- **Volume, tick and dollar bars** alongside time bars, from `Trades`.
- **Derived instruments**: a consolidated book across venues, and spreads
  and baskets built from legs, each presenting as an ordinary `Depth` or
  series.

**Calendars and time zones.**

```ocaml
type t   (* sessions, holidays, a UTC offset rule *)
val session : t -> float -> float * float   (* open, close holding a time *)
val is_open : t -> float -> bool
val next_open : t -> float -> float
val local : t -> float -> float             (* for axis labels *)
```

A calendar is data the user supplies; we ship the rule engine and two or
three examples (a US equity day, CME's near-24-hour session, crypto's
always-open). No tz database in the bundle: an offset rule is a short list
of transitions. `Sessions` (SVP, TPO), VWAP's anchor and the time axis then
use the calendar where they use UTC days today, and session breaks get
shading.

Also from [known gaps](known-gaps.md): indicator settings that can change
in place, and first compute spread over idle frames.

Done when: the market-maker demo shows markouts and imbalance on real
Binance data, and a US-equity sample draws with correct sessions.

## Phase 4: Tools, workspace and reference terminals

### Premade tools

A tool is a widget plus its wiring to the data model: give it a feed (or
your own data) and a link group, and it works. Each ships as a Bonsai
component and as a `Bonsai_term` component with the same inputs.

| Tool | Built from | Reads |
|---|---|---|
| Watchlist | `Table` with `Spark`, `Change` and flash | `Feed.watch` quotes |
| Chart | `Chart`, studies, drawings | bars, trades |
| Order book | `Ladder` | `Depth`, `Trades`, own orders |
| Time and sales | `Table`, newest first, size filter | `Trades` |
| Liquidity heatmap | `Chart` in heatmap style | `Book` from `Depth` |
| Footprint | `Chart` in footprint style | `Trades` |
| Depth curve | step area over `Depth.cum` | `Depth` |
| Positions and P&L | grouped `Table`, `Track`s | the user's positions |
| Orders and fills | `Table`, markers on the chart | the user's orders |
| Markouts | curve and `Matrix` | fills, mid |
| Option chain and surface (with `vol`) | `Table`, `Matrix` | quotes, `vol` |
| Order ticket | the input kit | instrument, link group |
| News | `Datatable` of headlines, `Text` reader | a news source (below) |
| Order lifecycle | lanes over time: sent, acknowledged, filled, cancelled | the user's order events |
| Risk slide | `Matrix` of P&L and greeks against shocks | positions, `vol` |
| Curve | `Curve` | quotes by tenor or strike |
| Logs and alerts | `Datatable` in follow-tail mode | any line or event source |
| Status bar | status badges, session clock, limit gauges | feed status, calendar |
| Command palette | `Command`, `Keymap` | `Feed.search` |

Rules for a tool:

- **It stands alone.** Any one can be dropped into someone else's Bonsai
  app with no workspace, layout or command bar around it.
- **Its inputs are data, not a vendor.** Positions, orders and fills come
  through small interfaces, so `sim`, a live system or a CSV all work.
- **It is thin.** If a tool needs logic the widget doesn't have, the logic
  goes into the widget or the headless layer, where the other target gets
  it too.
- **A user's own tool is the same kind of thing.** The premade ones are
  written against the public API only, and serve as the examples.

### News

News is data, and the libraries stay source-agnostic, but reading it well
is a tool worth building properly. The interface:

```ocaml
type item = {
  id : string; time : float; source : string;
  headline : string; symbols : string array; tags : string array;
  urgency : int;                                   (* 0 routine .. 2 flash *)
}
type t = {
  history : before:float -> count:int -> filter -> (item array -> unit) -> unit;
  subscribe : filter -> (item -> unit) -> (unit -> unit);
  body : id:string -> (Text.doc -> unit) -> unit;  (* fetched when opened *)
}
```

- **Headlines** are a `Datatable` over an append-only log: newest first,
  live items flashing in, read and unread state, filters by symbol, source,
  tag and urgency, and quick search.
- **Search** starts as a token scan over headlines (fast enough for a few
  hundred thousand); a small inverted index is the next step if needed.
- **Reader.** The `Text` widget, with symbols in the body as links that
  publish to the link group.
- **Linked both ways.** In a link group the list filters to the group's
  symbol; and items appear as markers on that symbol's chart at their
  times, so a move and its headline line up.
- **Duplicates.** The same story from two sources collapses under one row,
  by an id the adapter supplies or by normalised headline.
- The same three parts read anything shaped like news: filings, exchange
  notices, research notes, a desk's chat or run log.

A sample adapter over a public RSS feed lives in `demo/`.

### Workspace

What turns a set of tools into a terminal. Each piece is optional.

**Linking.** `tradecaml_js` already links charts in a layout (symbol,
interval, time range, crosshair). Lift that into a `Link` module any widget
joins:

```ocaml
type t                                    (* a link group, shown as a colour *)
type msg = Symbol of string | Interval of Interval.t
         | Range of float * float | Cursor of float | Price of float
val publish : t -> source:int -> msg -> unit
val subscribe : t -> (source:int -> msg -> unit) -> (unit -> unit)
```

Click a watchlist row and the chart, ladder and tape in the same group
follow. Hover the chart and the tape scrolls to that time.

**Layout.** A tiling tree: horizontal and vertical splits with ratios, tabs
in a leaf, draggable separators, keyboard moves. It serialises to a small
value. The tree is headless: the browser lays it out in pixels and the TTY
in cells, so one saved workspace opens on both. No floating windows; a user
who wants them brings their own layout and uses the tools directly.

**Commands and keys.** The workspace registers its own commands (open a
tool, split, move focus, switch link group, load a view) in the phase 2
[`Command` and `Keymap`](#keys-and-commands) libraries, and mounts the
palette and command line. This is what makes a terminal feel like one.

**Replay.** A scrubber (play, pause, speed, seek) that publishes time on
the link bus, so every tool shows the market as of that moment. It needs a
session recorder and replayer in `md`, which also gives the tools
deterministic tests and the docs site its data.

**Persistence.** One versioned workspace value: the layout tree, each
widget's settings, drawings, link groups. `save`/`load` on the TradingView
shim become a view of it.

**The framework from JavaScript.** Custom studies with a compute callback
over `Float64Array` views of the columns, tracks, and the new widgets, all
typed in [`tradecaml.d.ts`](../dist/tradecaml.d.ts).

### Two Bonsai packages

- **`tradecaml-bonsai`** (browser). A component per widget and per tool,
  taking snapshots as
  [`Tradecaml_bonsai`](../bonsai/src/tradecaml_bonsai.mli) does now.
- **`tradecaml-term`** (TTY). The same components over `Bonsai_term`, which
  Jane Street released in 2026: the Bonsai model drawn in a terminal.

The two expose the same component names and inputs wherever the target
allows, so an app's logic (state, linking, commands) is written once and
only the view layer is chosen per target. Shared logic lives in a
target-neutral library both depend on.

### Reference terminals

Two small apps under `terminal/`, on Binance's public data, built only from
the premade tools: a watchlist with sparklines, linked chart, order book,
tape, heatmap, a positions table fed by the toy market maker, and the
command bar.

- `terminal/web`: the Bonsai app.
- `terminal/tty`: the `Bonsai_term` app, with the same workspace file.

They are the integration test for everything above and the best showcase
the project can have. No open-source OCaml terminal exists today (a search
in November 2026 found OpenBB in Python, Fincept in C++ and Gloomberb in
TypeScript), so both would be firsts.

Order of work: browser tools first as each widget lands, with its TTY
renderer in the same change where it is cheap (table, ladder, sparkline,
tape) and soon after where it is not (chart, heatmap).

### Registry and blocks

The distribution model is shadcn's: hard parts in libraries, tools as
source you own.

- **Libraries (opam).** The headless layer, the widgets, the renderers,
  `Keymap`, `Command`. Versioned, benchmarked, not meant to be edited.
- **Tools (copied in).** `tradecaml add ladder` copies the tool's source
  (a few hundred lines against the public API) into the user's project,
  for the target they choose, with any tools it depends on. They edit it
  freely. This is how "variations are the user's job" works in practice.
- **Registry.** A directory in this repo with a manifest per tool: files,
  dependencies, targets. The CLI is a small native program; a registry URL
  lets a firm host its own internal tools the same way.
- **Tokens.** One theme definition (up, down, bid, ask, flash, stale,
  warning, selection, density) read by the browser and the TTY, extending
  today's `Theme`.
- **Blocks.** Premade arrangements: a market-maker dashboard, an execution
  blotter, an options desk, a news and watchlist monitor. Each is a
  workspace file and a few lines of wiring, added the same way.
- **Docs site.** Every widget, tool and block running live on recorded
  data, with its source and its `add` command beside it.

## Phase 5: `feed`, `sim`, `vol`

In this order, each feeding the next.
What phases 1 and 2 change is that each one lands with views ready for it.

**`feed`** (native). Started: Nasdaq ITCH decodes in
[`itch`](../src/itch/README.md), and [`Md.Orders`](../src/md/orders.mli) is the
order-by-order book it fills. Sequencing, pcap and the other venues remain.

- Decoders read from a `Bigstring` at an offset into a reusable mutable
  message, the same shape as `Lob`'s trade buffer: no closures, no
  allocation. Nasdaq TotalView-ITCH 5.0 first (fixed layouts, public
  samples), then Databento DBN, then CME MDP 3.0, whose SBE messages are
  generated from the exchange schema at build time.
- A book builder: ITCH order messages into `Lob`-style L3 state and out to
  `Depth`; MDP's price-level updates straight into `Depth`.
- Sequencing: MoldUDP64 and MDP packet sequence numbers, gap detection, and
  the snapshot-and-replay recovery state machine, tested with dropped and
  reordered packets.
- A pcap reader, so benchmarks replay captured files.
- Benchmark: messages a second decoded and applied to a book, against a
  named C or Rust decoder on the same file.

**`sim`**. Started as [`blind`](../src/blind/README.md): fills of any size from
[`hindsight`](../src/hindsight/README.md), a reaction time, fees and rebates,
strategies the compiler stops from looking ahead, and sweeps on every core with
[`cores`](../src/cores/README.md). Nobody in the recording reacts to the
strategy, which replaying through `Lob` would not get right either. Whoever it
trades ahead of keeps waiting, though, so it can't trade the same lots twice.
A strategy can work any number of prices a side, and the same one runs at a real
exchange through `Blind.Live` and [`working`](../src/working/README.md). Still to
do: timers, and an estimate of queue position for data without individual orders.
The plan was:

- A discrete-event loop over an int-keyed binary heap: market events from
  `feed`, the strategy's own orders after a latency model, timers.
- Two fill models: exact, replaying L3 through `Lob` with the strategy's
  orders in the queue; and estimated queue position for L2-only data.
- Fees and rebates per venue; deterministic for a seed, with no wall clock.
- A strategy is a small record of callbacks on events with a context for
  placing orders, the same interface a live order-entry adapter would give.
- Output is `Trades`, `Track`s and tables: fills, inventory, P&L, markouts
  and fill rates, drawn by the phase 2 and 3 views with no extra code.
- Parameter sweeps in parallel using OxCaml's data-race-free parallelism,
  with results into a `Matrix`.

**`vol`**. As planned: Black-Scholes and Black-76 with greeks, the "Let's
Be Rational" implied-vol solver, SVI and SSVI with no-arbitrage checks. The
smile is a line pane, the surface a `Matrix`, the option chain a `Table`.

## Other libraries worth building

Ranked by how much the rest of the suite gains.

1. **`stats`: online statistics.** A log-bucketed latency histogram
   (HDR-style), streaming quantiles, exponentially weighted variance and
   covariance, realised-volatility estimators. Scope already lists latency
   histograms; `sim` reports and `vol` both need the rest. Small, and a good
   fit for `[@zero_alloc]`.
2. **`store`: a tick store.** Memory-mapped columnar files in the same
   chunk layout as `Column`, append-only, read by time range. It lets
   `feed` captures, `sim` runs and the charts share data without
   re-decoding, and makes million-bar history a file open instead of a
   download. Importers for CSV and DBN; no Parquet or Arrow.
3. **`ring`: handoff between threads.** A single-producer single-consumer
   ring buffer and a seqlock snapshot cell, for feed handler → strategy →
   UI. This is where OxCaml's modes (portable, contended) earn their keep,
   and it is a standard interview topic. Done, as
   [`handoff`](../src/handoff/README.md). Instead of the seqlock it has a table that
   says which keys changed, where the reader never has to try again.
4. **`oe`: order entry.** The order state machine (new, partially filled,
   pending cancel, rejected…) as a checked core, plus a FIX 4.4 session and
   Nasdaq OUCH. Paired with `sim`, a strategy runs unchanged live or
   simulated. The core is done, as [`working`](../src/working/README.md), and
   `blind` runs on it. OUCH's messages are easy to write yourself on top, so they
   are [an example](../examples/ouch_example.ml). A FIX session, with its sequence
   numbers and resends, isn't, so it is a library: [`fix`](../src/fix/README.md)
   (done). Orders over it are [another example](../examples/fix_orders.ml).
5. **`risk`: positions and limits.** What an order could still do belongs to
   `working`, which keeps a position inside its limit whatever crosses on the wire.
   Size, notional and price checks are a comparison each, so they are examples.
   Aggregating greeks waits for `vol`.
6. **Execution schedules.** TWAP, VWAP and participation as examples on
   `sim`, not a library, unless a shared core emerges.

Not planned: news and fundamentals *sources*, screeners, portfolio
optimisers, alert engines, and chart-rule backtests. Reading news is a
[tool we build](#news); supplying it is the user's. Screeners and
fundamentals are a `Datatable` with filters over the user's data. The last
is ruled out in [scope](scope.md).

## Open decisions

- **Bonsai versions.** The browser component targets Bonsai v0.18 with a
  vendored `ppx_css`. `Bonsai_term` may need a newer Bonsai; check before
  phase 4 whether both packages can share one version in the OxCaml switch,
  and move the browser component forward if not.
- **A network feed in the TTY.** The browser gets WebSocket and fetch for
  free. A native terminal needs an HTTP and WebSocket client for the
  Binance demo; that belongs in `demo/`, not in a library.
- **Where `md` lives.** A new library beside `market`, or `market` grows
  and `Book` and `Gen` move out of it. A new library keeps `market`'s
  interface stable.
- **Wasm.** `wasm_of_ocaml` has 31-bit ints but a native, cheap int64,
  and may be faster for decoders and the simulator in a browser.
  Worth one benchmark after phase 2, not before.
- **When compatibility styles leave the core.** Renko, Kagi, point and
  figure and line break could move to examples once phase 2's surface makes
  a custom series cheap to write.
