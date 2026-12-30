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
  <b>Extremely fast building blocks for trading software.</b><br>
  Charts, live tables, order books, backtests and broker connections.<br>
  Take one piece, or all of them.
</p>

<p align="center">
  <a href="https://github.com/jackoregankenny/tradecaml/actions/workflows/ci.yml"><img alt="CI" src="https://github.com/jackoregankenny/tradecaml/actions/workflows/ci.yml/badge.svg?branch=main"></a>
  <img alt="OxCaml 5.2" src="https://img.shields.io/badge/OxCaml-5.2-ec6813">
  <img alt="Runs native and in the browser" src="https://img.shields.io/badge/runs-native%20%C2%B7%20browser-5b5bd6">
  <a href="LICENSE"><img alt="MIT licence" src="https://img.shields.io/badge/licence-MIT-blue"></a>
</p>

<p align="center">
  <a href="https://jackoregankenny.github.io/tradecaml/"><b>Try the demos</b></a> ·
  <a href="#libraries"><b>What’s inside</b></a> ·
  <a href="#get-started"><b>Get started</b></a> ·
  <a href="#how-fast-is-it">How fast is it?</a>
</p>

---

The screen above is [about 200 lines of code](demo/terminal.ml). It runs in your browser,
with a made-up market behind it. [Try it](https://jackoregankenny.github.io/tradecaml/terminal.html).

## Why I made this

I was building my own tools for quantitative finance, and for watching what my systems are
doing. It started as a chart like TradingView’s. Then I kept needing the pieces around it: a
price ladder, an order book, a table that keeps up, a backtest I could believe. I couldn’t
find good ones that were also fast, so I made them.

You can’t see my tools, but a lot of this is running inside them. These are the pieces I
think other people could use.

**Fast is the point.** With a million candles loaded, the chart draws 120 frames a second while
prices change. TradingView’s free library, Lightweight Charts, manages 2 or 3.
[See the numbers](#how-fast-is-it).

<a id="libraries"></a><a id="the-kit"></a>

## What’s inside

Each name links to a short page that says what the piece does and how to add it to
your project.

**For the screen**

- **A charting library that’s super fast**, called [`Chart`](src/web/README.md#a-chart).
  21 kinds of chart, and still smooth with a million candles.
- **A price ladder**, called [`Ladder_view`](src/web/README.md#a-price-ladder).
  Who is waiting to buy and sell at each price, with your own orders marked.
- **A live table**, called [`Table_view`](src/web/README.md#a-live-table). For watchlists,
  orders and trades. Sort, filter and group 100,000 rows while they change.
- **A command bar**, called [`Palette_view`](src/web/README.md#a-command-bar).
  Press Cmd-K, type a few letters, press Enter.
- **Tiny line charts**, called [`Spark`](src/web/README.md#a-tiny-line-chart). Small enough
  for a table cell.
- **A profit curve you can question**, called
  [`Profit_view`](src/web/README.md#profit-over-time). Drag across any stretch to see its
  worst fall, how long it took to get back, and where the money went.
- **A chart of live results against the backtest**, called
  [`Still_view`](src/web/README.md#is-it-still-working). See how much has changed and when.
- **Linked charts that show where a strategy loses money**, called
  [`Slice_view`](src/web/README.md#linked-charts-of-your-trades). Pick some trades in one
  chart, and the others follow.
- **A map of every order you could have placed**, called
  [`Hindsight_view`](src/web/README.md#a-map-of-past-orders).

**For trading**

- **A matching engine**, called [`lob`](src/lob/README.md). The part of an exchange
  that pairs buyers with sellers.
- **An order keeper**, called [`working`](src/working/README.md). Say what you want to
  buy and sell. It works out which orders to send, move and cancel, and keeps you
  inside your limit.
- **A broker connection**, called [`fix`](src/fix/README.md). It speaks FIX, the language
  most brokers use, and catches up by itself when the line drops.
- **A backtester that catches you cheating**, called [`blind`](src/blind/README.md). Test a
  strategy on a past day. Reading ahead in an array of prices won’t compile.
- **A time machine for orders**, called [`hindsight`](src/hindsight/README.md). Place any
  order in a past day and see if, and when, it would have traded.

**For market data**

- **A live order book**, called [`md`](src/md/README.md). Keeps prices up to date, notices
  when messages go missing, and reconnects.
- **A reader for Nasdaq’s files**, called [`itch`](src/itch/README.md). Every visible
  order placed on Nasdaq in a day, in every stock.
- **A report card for your trades**, called [`micro`](src/micro/README.md). What the price
  did after each one, who was pushing the market, and the day’s average price.
- **A record of your profit**, called [`profit`](src/profit/README.md). It splits what you
  made into good prices, what happened just after, holding on and fees.
- **A check that your strategy still works**, called [`still`](src/still/README.md).
  Compare live days with the backtest as often as you like. Looking more often doesn’t
  add [false alarms](src/still/README.md#good-to-know).
- **A check on your luck**, called [`slice`](src/slice/README.md). Find the trades that lose
  money, then see how often luck alone would look as bad.
- **Indicators**, called [`ta`](src/ta/README.md). Moving averages, RSI, MACD, Bollinger
  bands, and the parts to make your own.
- **Trading hours**, called [`cal`](src/cal/README.md). When exchanges open and close, with
  holidays, half days and time zones.
- **Measures of delay and price swings**, called [`stats`](src/stats/README.md). How slow
  your slowest moments are, and how much a price jumps about.

**For using every core of your machine**

- **Many jobs at once**, called [`cores`](src/cores/README.md). Try hundreds of strategies
  side by side.
- **A fast lane between cores**, called [`handoff`](src/handoff/README.md). Pass live data
  from one core to another without either waiting.

**Not building for a browser?** Every screen piece comes in two halves, and the half
that does the thinking draws nothing. Use [`engine`](src/engine/README.md) for charts,
[`ui`](src/ui/README.md) for ladders, [`table`](src/table/README.md) for tables and
[`keys`](src/keys/README.md) for shortcuts and commands, then draw them your own way.

**The small parts underneath:** [`colstore`](src/colstore/README.md) stores long lists of
numbers, [`market`](src/market/README.md) holds price bars, [`downsample`](src/downsample/README.md)
draws a million points as a few thousand, [`scale`](src/scale/README.md) does axes and number
text, and [`pure`](src/pure/pure.ml) is the safe part of the standard library that `blind`
uses.

## Get started

### Just the chart, in any web page

There’s nothing to install. Save this as a file and open it in your browser.

```html
<div id="chart" style="height: 400px"></div>
<script src="https://jackoregankenny.github.io/tradecaml/tradecaml.js"></script>
<script>
  tradecaml.candleChart(document.getElementById("chart"), {
    datafeed: tradecaml.syntheticFeed(), symbol: "UREA", interval: "15m",
    timeZone: "America/New_York",
  });
</script>
```

Those are made-up prices. [Put in your own](docs/api.md#javascript). For a real site, download
[the file](https://jackoregankenny.github.io/tradecaml/tradecaml.js) and serve your own copy,
because the one at that address changes when I update it.

### Everything, in OxCaml

tradecaml is written in [OxCaml](https://oxcaml.org), a version of OCaml made by Jane
Street. This gets everything, compiler included, and takes about half an hour the first
time. It’s for a Mac with [Homebrew](https://brew.sh). [On Linux](docs/building.md#install), only
the first line is different.

```sh
brew install opam autoconf automake pkgconf
git clone https://github.com/jackoregankenny/tradecaml.git
cd tradecaml
scripts/install.sh
eval "$(opam env --switch=./.oxcaml --set-switch)"
```

Then pick a guide.

- **[Build your first trading screen](docs/guides/first-screen.md).** A live price, a ladder
  and your profit, with buttons to buy and sell. It’s 74 lines, one step at a time.
- **[Test a strategy without fooling yourself](docs/guides/honest-test.md).** Run a rule on
  past days. Then find out if it was good or just lucky.

To use a piece in your own project, name it in your `dune` file:

```lisp
(executable
 (name page)
 (modes js)
 (libraries tradecaml tradecaml-web))
```

This is a chart with 5,000 made-up bars, an average line and a live price:

```ocaml
open Tradecaml
open Tradecaml_web

let place id = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |]

let bars = Gen.bars 5_000
let chart = Chart.create_candles ~parent:(place "chart") ~name:"TEST" bars
let average = Chart.add_indicator chart (Sma 20)
let trade price = Chart.tick chart ~price ~volume:5.
```

[The whole page](examples/page/page.ml) adds a ladder, a table and a command bar, and is
under 90 lines. There is [a small working program](examples) for the other pieces too.
They run with the tests, so they can’t go out of date.

**Using TradingView’s Charting Library?** `tradecaml.widget` takes the same settings and
data for [the calls people use most](docs/api.md#tradingview-compatibility).
**Using Bonsai?** There is [a chart component](bonsai/README.md).

## Every order you could have placed

<p align="center">
  <a href="https://jackoregankenny.github.io/tradecaml/hindsight.html">
    <picture>
      <source media="(prefers-color-scheme: light)" srcset="docs/img/hindsight-light.png">
      <img src="docs/img/hindsight-dark.png" alt="A map of time against price. Each point is an order that could have been placed there, green if the market ten seconds after it filled had it ahead and red if behind" width="100%">
    </picture>
  </a>
</p>

Every point is an order. Buys are below the market and sells are above it. Green means
that ten seconds after it traded, the price had moved its way. Red means it hadn’t.

[Try it](https://jackoregankenny.github.io/tradecaml/hindsight.html), and point at any order
to follow its life. The answers come from [`hindsight`](src/hindsight/README.md). On a real
Nasdaq day I checked 120,000 random orders one message at a time, and
[every answer matched](src/hindsight/README.md#on-real-orders).

## Where does it lose money?

<p align="center">
  <a href="https://jackoregankenny.github.io/tradecaml/slice.html">
    <picture>
      <source media="(prefers-color-scheme: light)" srcset="docs/img/slice-light.png">
      <img src="docs/img/slice-dark.png" alt="Six linked charts of 60,605 simulated trades. Trades made when few orders were waiting on our side are picked in the first chart. They lost 2.27 ticks each on average, and the other five charts show only those trades" width="100%">
    </picture>
  </a>
</p>

Each chart shows the same 60,000 made-up trades in a different way. Drag across one, and the
others follow at once. Here I picked the trades made when few orders were waiting on our
side, and they lose money whatever the time of day.

Look for long enough and you will always find something that seems to lose. So the page also
runs the same search on mixed-up results, and tells you how often luck does as well as you
did. [Try it](https://jackoregankenny.github.io/tradecaml/slice.html), then press “Scramble
the results”. That gives every trade another one’s result. See what you can still find.

It is made with [`Slice_view`](src/web/README.md#linked-charts-of-your-trades) and
[`slice`](src/slice/README.md).

## A backtester that catches you cheating

It is easy to write a test that looks at tomorrow’s price by mistake. It makes a bad
strategy look brilliant, and nothing crashes. With [`blind`](src/blind/README.md), this
doesn’t compile:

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

<p align="center">
  <a href="https://jackoregankenny.github.io/tradecaml/blind.html">
    <picture>
      <source media="(prefers-color-scheme: light)" srcset="docs/img/blind-light.png">
      <img src="docs/img/blind-dark.png" alt="A heatmap of the morning profits of 80 market makers with the best one selected, its profit falling once the afternoon starts, and 51 days of the same choice: the mornings add up to 3271 ticks and the afternoons to a loss of 494" width="100%">
    </picture>
  </a>
</p>

Luck is the other way to fool yourself, and no compiler can catch it. In the picture, 80
trading rules run each morning and only the best one is kept. By the afternoon it is worth about
nothing. I also tried [540 rules](examples/sweep.ml) on six real stocks. The best one made
money in all six that morning, and in only one that afternoon.

[Try to cheat](https://jackoregankenny.github.io/tradecaml/blind.html). There is also
[a list of what it can’t catch](src/blind/README.md#limits).

## How fast is it?

Against TradingView’s Lightweight Charts, on the same page with the same million candles:

| | tradecaml | Lightweight Charts 5.2.1 |
|---|---|---|
| Live prices | 120 frames a second | 2–3 |
| Dragging with every bar on screen | 120 frames a second | 2 |
| Time to load | 0.12–0.15 s | 0.92–1.03 s |
| Memory | 148–166 MB | 0.9–2.3 GB |

With 10,000 candles or fewer, both are perfectly smooth.
[How I measured it, and the full table](docs/performance.md#against-lightweight-charts-candles).

And some of the parts:

| | Time | To check it, run |
|---|---|---|
| One order through the matching engine, with about 169,000 already waiting | 47 ns | `scripts/bench.sh lob_bench 4000000` |
| One Nasdaq message, keeping the books of all 8,906 stocks | 60 ns | `scripts/fetch-data.sh itch-head`, then `scripts/bench.sh itch_bench` |
| Passing a number from one core to another | 83 ns | `scripts/bench.sh bench_handoff` |
| Checking and reading a message from a broker | 0.41 µs | `scripts/bench.sh bench_fix` |
| Trying 540 strategies on 1.35 million market events, on 12 cores | 3.9 s | [`sweep`](examples/sweep.ml) |

A nanosecond (ns) is a billionth of a second. All of this was measured on an M4 Pro laptop.

## Pictures

<table>
  <tr>
    <td width="50%"><a href="docs/chart-types.md#footprint"><img src="docs/img/footprint.png" alt="Footprint chart"></a><br><b>Footprint.</b> How much was bought and sold at each price, inside each bar.</td>
    <td width="50%"><a href="docs/chart-types.md#liquidity-heatmap"><img src="docs/img/heatmap.png" alt="Liquidity heatmap"></a><br><b>Liquidity heatmap.</b> How much was waiting at each price as the day went on. Brighter is more.</td>
  </tr>
  <tr>
    <td><a href="docs/chart-types.md#session-volume-profile-and-tpo"><img src="docs/img/tpo.png" alt="TPO"></a><br><b>TPO.</b> When the price was at each level in a day, coloured from early to late.</td>
    <td><a href="docs/chart-types.md#session-volume-profile-and-tpo"><img src="docs/img/svp.png" alt="Session volume profile"></a><br><b>Session volume profile.</b> How much traded at each price, each day.</td>
  </tr>
  <tr>
    <td><a href="docs/chart-types.md#renko-line-break-kagi-point--figure"><img src="docs/img/kagi.png" alt="Kagi"></a><br><b>Kagi.</b> A line that turns only when the price has moved far enough.</td>
    <td><a href="docs/chart-types.md#renko-line-break-kagi-point--figure"><img src="docs/img/renko.png" alt="Renko"></a><br><b>Renko.</b> A new brick each time the price moves by a set amount.</td>
  </tr>
</table>

[See every kind of chart](docs/chart-types.md).

## Why OxCaml?

It looks like OCaml, and the compiler checks more for you.

- **It can tell when code looks at something it shouldn’t.** That is how `blind` catches a
  test peeking.
- **It can promise that code makes no garbage.** Most programs stop now and then to clean up
  memory. Over 220 functions here are checked to make none, except when a list runs out of
  room and has to grow.
- **It can stop two cores changing the same thing at once.** That mistake is hard to find in
  a running program. With `cores` and `handoff`, it’s an error before you can run it.
- **It runs in both places.** The same code makes a fast program on your machine and a page
  in the browser.

## Can I trust it?

Most pieces are tested against a second version, written to be simple instead of fast.
Thousands of random steps go through both, and every answer must match. They are also tested
against real data and other people’s software. `blind` agrees with a second simulator on
[1.18 million pretend trades](src/blind/README.md#how-its-tested) over a real Nasdaq day, and `fix`
trades with [QuickFIX](src/fix/README.md#how-its-tested), a well-known FIX engine.

It is still young. Names and functions may change. It isn’t on opam, OCaml’s package site,
so you install it from here. There are no ready-made exchange connections: you write a small
adapter, and there are two to copy, for [Binance](test/md/binance_spot.ml) and
[OKX](test/md/okx_books.ml). `fix` has never been connected to a real broker.
[Everything I know is missing](docs/known-gaps.md).

## Also worth a look

[TOTEMui](https://totem.iltim.as/) is a very cool library I had no part in: radar scopes, dials, meters
and timelines for Svelte 5, inspired by air traffic control screens, oscilloscopes and mixing
desks. The code is [on GitHub](https://github.com/iltimasd/totemui).

## More to read

[Install](docs/building.md) · [Charts in OCaml and JavaScript](docs/api.md) ·
[Kinds of chart](docs/chart-types.md) · [Speed](docs/performance.md) ·
[What’s missing](docs/known-gaps.md) · [What belongs here](docs/scope.md) ·
[What’s next](docs/roadmap.md) · [Help out](CONTRIBUTING.md)

The demos use made-up market data. [The gallery](https://jackoregankenny.github.io/tradecaml/gallery.html) also
shows live Bitcoin prices, trades and orders from Binance. tradecaml has no connection to TradingView, Binance or
Jane Street.

Free to use under the [MIT licence](LICENSE). The copy of [`ppx_css`](.oxcaml/vendor/ppx_css)
in this repository has its own MIT licence, from Jane Street.
