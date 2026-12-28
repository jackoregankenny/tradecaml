<p align="center">
  <a href="https://jackoregankenny.github.io/tradecaml/terminal.html">
    <picture>
      <source media="(prefers-color-scheme: light)" srcset="docs/img/terminal-light.png">
      <img src="docs/img/terminal-dark.png" alt="A trading terminal built with tradecaml: watchlist, candles, footprint, trade tape and depth ladder" width="100%">
    </picture>
  </a>
</p>

<h1 align="center">tradecaml</h1>

<p align="center">
  <b>Everything you need to build a trading terminal, in OxCaml.</b><br>
  Order books, market data, tables, ladders and charts. Small libraries, fast enough to forget about.
</p>

<p align="center">
  <a href="https://github.com/jackoregankenny/tradecaml/actions/workflows/ci.yml"><img alt="CI" src="https://github.com/jackoregankenny/tradecaml/actions/workflows/ci.yml/badge.svg?branch=main"></a>
  <img alt="OxCaml 5.2" src="https://img.shields.io/badge/OxCaml-5.2-ec6813">
  <img alt="Runs native and in the browser" src="https://img.shields.io/badge/runs-native%20%C2%B7%20browser-5b5bd6">
  <a href="LICENSE"><img alt="MIT licence" src="https://img.shields.io/badge/licence-MIT-blue"></a>
</p>

<p align="center">
  <a href="https://jackoregankenny.github.io/tradecaml/terminal.html"><b>Open the live terminal</b></a> ·
  <a href="https://jackoregankenny.github.io/tradecaml/hindsight.html"><b>Hindsight</b></a> ·
  <a href="https://jackoregankenny.github.io/tradecaml/blind.html"><b>Blind</b></a> ·
  <a href="https://jackoregankenny.github.io/tradecaml/gallery.html">Live BTC gallery</a> ·
  <a href="https://jackoregankenny.github.io/tradecaml/index.html">A million bars</a> ·
  <a href="#the-kit">The kit</a> ·
  <a href="#performance">Performance</a> ·
  <a href="#quick-start">Quick start</a>
</p>

---

The terminal above is [one OCaml file](demo/terminal.ml). It runs in your
browser with a simulated market, and it uses the same libraries that run
natively in a trading system.

tradecaml is a kit, not a framework. Take the matching engine and nothing
else, or take the lot. Each library is small, has a documented interface, and
knows nothing about where your data comes from.

## Hindsight: every order you could have placed

<p align="center">
  <a href="https://jackoregankenny.github.io/tradecaml/hindsight.html">
    <picture>
      <source media="(prefers-color-scheme: light)" srcset="docs/img/hindsight-light.png">
      <img src="docs/img/hindsight-dark.png" alt="A map of time against price. Each point is an order that could have been placed there, green if the market ten seconds after it filled had it ahead and red if behind" width="100%">
    </picture>
  </a>
</p>

You can replay a trading day and ask what would have happened to one order.
[`hindsight`](src/hindsight/README.md) answers for all of them at once. Every
point in the picture is an order: a buy below the market, a sell above it. The
colour compares the price it got with the market ten seconds later: green is
ahead, red is behind.

You can also read the displayed sizes after any event and follow an order
through partial fills. The model assumes nobody reacts to it and the
recorded market still trades the same volume. On a real Nasdaq day, its
answers for 120,000 random orders in six busy stocks
[all matched](src/hindsight/README.md#on-real-orders) following each one
message by message.

[Try it live](https://jackoregankenny.github.io/tradecaml/hindsight.html) with a
simulated market, and point at any order to see its life.

## Blind: backtests that can't cheat

A backtest that peeks at the future looks brilliant and never crashes. With
[`blind`](src/blind/README.md) it doesn't compile:

```ocaml
open Pure

let quote (prices : int array) =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    #{ bid = prices.(Blind.Past.event past + 1); bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
```

```
5 |     #{ bid = prices.(Blind.Past.event past + 1); bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
                 ^^^^^^
Error: This value is "immutable"
         because it is used inside the function [...]
         which is expected to be "stateless".
       However, the highlighted expression is expected to be "read_write".
```

Nor does remembering the last run, recording a live book, or
[testing twice](src/blind/README.md#what-does-not-compile) on data you had set
aside. What types can't catch is [listed too](src/blind/README.md#limits).

The checks cost nothing at run time, so [540 market makers](examples/sweep.ml),
half of them working three prices a side, get through a real morning in SPY, 1.35
million events, in under five seconds. In all six stocks we tried, the best of them made
money that morning, after fees. In five of the six it made none that afternoon.

<p align="center">
  <a href="https://jackoregankenny.github.io/tradecaml/blind.html">
    <picture>
      <source media="(prefers-color-scheme: light)" srcset="docs/img/blind-light.png">
      <img src="docs/img/blind-dark.png" alt="A heatmap of the morning profits of 80 market makers with the best one selected, its profit falling once the afternoon starts, and 51 days of the same choice: the mornings add up to 3271 ticks and the afternoons to a loss of 494" width="100%">
    </picture>
  </a>
</p>

That is luck, and it is the part no compiler can catch. The picture is a
simulated market: each morning the best of 80 rules wins, and in the afternoon
it is worth about nothing.
[Try it live](https://jackoregankenny.github.io/tradecaml/blind.html), and try
to cheat.

## What you test is what you run

The strategy you tested runs at a real exchange with
[`Blind.Live`](src/blind/README.md#at-an-exchange), unchanged. Under both is
[`working`](src/working/README.md), which knows your own orders. Say what you want
at each price, and it works out the messages. Tell it what the exchange answers,
and it knows what could still trade:

```ocaml
Working.want orders Buy ~price:99 ~lots:10;
Working.update orders ~limit:10;             (* a new order for ten *)
Working.want orders Buy ~price:98 ~lots:10;
Working.update orders ~limit:10;             (* move it, before any answer *)
```

Between sending and hearing back, an order can be anything it was or was asked to
become, and fills keep arriving. `working` counts the worst case, so your position
can't pass its limit however the messages cross. With that done, [an order
ticket](examples/ticket_example.ml) that checks every limit is 44 lines, and
[an adapter for Nasdaq's order protocol](examples/ouch_example.ml) is 98.

<a id="libraries"></a>

## The kit

| You need | Take | You get |
|---|---|---|
| A matching engine | [`lob`](src/lob/README.md) | Price-time priority; limit, market, IOC and FOK orders; cancel and amend |
| A live market connection | [`md`](src/md/README.md) | A depth book, an order-by-order book and a trade tape, gap detection and recovery, reconnection with backoff |
| To know where to rest an order | [`hindsight`](src/hindsight/README.md) | Past books, first fills and how many lots each event could trade |
| To test a strategy | [`blind`](src/blind/README.md) | Replays a day with orders at any number of prices, true queue positions, partial fills, reaction times and fees, and a compiler that refuses strategies that look ahead |
| To send orders | [`working`](src/working/README.md) | Turns the prices you want into new, moved and cancelled orders, and keeps your position inside a limit while messages cross |
| To reach a broker | [`fix`](src/fix/README.md) | A FIX 4.2, 4.4 or 5.0 session that asks for what it missed, resends what they did, and carries on after a crash |
| Every core you have | [`cores`](src/cores/README.md) | A parallel `map` that can't share mutable data by accident |
| To get data from one core to another | [`handoff`](src/handoff/README.md) | Every trade in order, or the newest quote for each instrument that changed, without locks |
| Real exchange data | [`itch`](src/itch/README.md) | Nasdaq's full order feed, decoded in place, with each stock's true queue order |
| To know how you traded | [`micro`](src/micro/README.md) | Markouts, order flow, sweeps, session VWAP, volume at price, as-of joins |
| Latency and volatility | [`stats`](src/stats/README.md) | Latency histograms that don't hide stalls, moving averages, realised volatility |
| Trading hours | [`cal`](src/cal/README.md) | Exchange sessions, holidays, half days and time zones |
| A watchlist or blotter | [`table`](src/table/README.md) | Sort, filter, group and total 100,000 live rows, drawing only the visible ones |
| A depth ladder | [`ui`](src/ui/README.md) | Price rows with your orders, traded volume, grouping and centring |
| Shortcuts and a command bar | [`keys`](src/keys/README.md) | Key sequences, fuzzy search and typed commands |
| Studies | [`ta`](src/ta/README.md) | Rolling windows, smoothing and extremes to build your own indicators from |
| Charts | [`engine`](src/engine/README.md), [`web`](src/web/README.md) | 21 chart types including footprint, heatmap and market profile, on WebGPU or Canvas |

Underneath are [`colstore`](src/colstore/README.md) for growing columns of
numbers, [`market`](src/market/README.md) for bars and books,
[`downsample`](src/downsample/README.md) for drawing a million points as a few
thousand, [`scale`](src/scale/README.md) for axes and number formatting, and
[`pure`](src/pure/pure.ml), the parts of the standard library a strategy may use.

## What it reads like

A resting order, and one that trades against it:

```ocaml
open Tradecaml

let () =
  let book = Lob.create () in
  let _ : int = Lob.limit book ~id:1 ~side:Sell ~price:10_050 ~qty:300 ~tif:Day in
  let filled = Lob.limit book ~id:2 ~side:Buy ~price:10_060 ~qty:100 ~tif:Ioc in
  (* The trade prints at the resting order's price, not the taker's limit. *)
  assert (filled = 100);
  assert (Lob.trades book = 1 && Lob.trade_price book 0 = 10_050);
  assert (Lob.resting book 1 = 200)
```

That is a [real program](examples/lob_example.ml). So is every file in
[`examples/`](examples), and they all run with the tests.

## Why OxCaml

[OxCaml](https://oxcaml.org) is Jane Street's branch of OCaml. It keeps the
language and adds control over memory, checked by the compiler.

- **A strategy can't see the future.** The compiler tracks which functions can
  reach data they weren't handed. That is what `blind` is made of.
- **The build fails if a hot path could allocate.** Over 220 public functions are
  marked `[@@zero_alloc]`, from matching an order to updating the ladder.
  Growth happens in a few slow paths, each marked `[@zero_alloc assume]` so you can find them.
- **Numbers stay out of the heap.** Unboxed floats and tuples cross function
  calls without garbage for the collector to chase.
- **Cores can't race.** Handing another core something it could change under you
  is a type error.
- **One codebase, two targets.** The same engine compiles to native code and,
  through js_of_ocaml, to the browser.

## Performance

Measured on an M4 Pro. Run any of these yourself with `scripts/bench.sh <name>`.

| | Time | Benchmark |
|---|---|---|
| Matching engine, one operation with 100,000 resting orders | 58 ns | `lob_bench` |
| Decoding a Nasdaq message, and keeping the book for all 8,906 stocks | 63 ns | `itch_bench` |
| Checking a FIX execution report and reading six fields | 0.75 µs | `bench_fix` |
| Getting a number to another core, half of there and back | 83 ns | `bench_handoff` |
| Recording a market event with fills and displayed sizes | 148 ns | `hindsight_bench` |
| Colouring a 1,400 × 200 map over 1M events | 8.2 ms | `fill_map_bench` |
| Trying 540 strategies on SPY's morning, 1.35M events, 12 cores | 4.3 s | [`sweep`](examples/sweep.ml) |
| Matching a trade to the latest quote, joining two sorted columns | 2.9 ns | `micro_bench` |
| Ladder update after one price change | 59 ns | `ui_bench` |
| Ladder update after 200 price changes | 2.5 µs | `ui_bench` |
| Preparing a frame of a line chart with all 1M points in view | 0.05 ms | `bench` |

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

[How it stays that fast →](docs/performance.md)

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

Candles, bars, lines, areas and baselines too, on regular, log, percent and
indexed scales, with drawing tools and multi-chart layouts.
[All chart types →](docs/chart-types.md)

## Quick start

tradecaml needs the OxCaml compiler, which takes about half an hour to build
the first time. [docs/building.md](docs/building.md) has the one-time setup.
Then, from a checkout:

```bash
scripts/build.sh @demo
```

```bash
python3 -m http.server 8765 --directory _build/default/demo
```

Open <http://localhost:8765/terminal.html>. For your own project there are
three packages, installed from this repository since none is on opam yet:

| Package | For |
|---|---|
| `tradecaml` | The headless libraries. No JavaScript dependency. |
| `tradecaml-web` | Browser charts, ladder, table and command palette. |
| `tradecaml-bonsai` | A [Bonsai](bonsai/README.md) chart component. |

Already using TradingView's Charting Library? `tradecaml.widget` takes the same
options and datafeed for the calls integrations use most.
[What's covered →](docs/api.md#tradingview-compatibility)

## How it fits together

Each library depends only on those before it.

```mermaid
graph LR
  pure --> colstore
  colstore --> downsample --> engine
  scale --> downsample
  colstore --> market --> ta --> engine
  scale --> market
  colstore --> md --> micro --> ui
  colstore --> table
  scale --> table
  colstore --> lob
  colstore --> hindsight --> ui
  hindsight --> blind
  colstore --> working --> blind
  hindsight --> itch
  md --> itch
  pure --> cal --> fix
  colstore --> fix
  colstore --> handoff
  engine --> web
  ui --> web
  table --> web
  keys --> web
  web --> bonsai
  colstore --> stats
  cores
```

## How it's tested

Most libraries are checked against a second, deliberately simple version of
themselves: thousands of random operations go through both, and every visible
result must match. The matching engine also survives a stress run that fails
its memory allocations on purpose. The connection code is run through 4,000
random schedules of drops, gaps and stalls. `blind` agrees with a separate
replay on [every one of 1.18 million trades](src/blind/README.md#how-its-tested)
in 18 stocks over a real Nasdaq day. `working` also trades against a pretend
exchange that delays, refuses and disconnects, and never once passes its limit.
`fix` has [a test for each rule](test/fix/rules.md) of a FIX session, and
[trades with QuickFIX](src/fix/README.md#how-its-tested), an engine it shares nothing with.
`handoff` runs small cases in [every order](test/handoff/README.md) of two cores' steps
that could make a difference.

## Status

The interfaces may still change, and nothing is published to opam yet. There
are no ready-made exchange connections: you supply a small adapter, and
[the tests](test/md/binance_spot.ml) have two to copy. [Known gaps](docs/known-gaps.md)
lists what is missing or approximate, and the [roadmap](docs/roadmap.md) says
what comes next, starting with options pricing.

## Documentation

[API](docs/api.md) · [Chart types](docs/chart-types.md) · [Performance](docs/performance.md) ·
[Building](docs/building.md) · [Scope](docs/scope.md) · [Roadmap](docs/roadmap.md) ·
[Known gaps](docs/known-gaps.md) · [Contributing](CONTRIBUTING.md)

All market data in the terminal, Hindsight and million-bar demos is synthetic. The
gallery streams BTC/USDT from Binance's public market data. tradecaml isn't
affiliated with TradingView, Binance or Jane Street.

## Licence

[MIT](LICENSE). The vendored [`ppx_css`](.oxcaml/vendor/ppx_css) keeps its own MIT licence (Jane Street).
