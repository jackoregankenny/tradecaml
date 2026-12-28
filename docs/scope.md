[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# Scope

tradecaml builds what a professional trading desk would use. That means
a market maker, a prop shop or an execution desk. A feature that exists only
because TradingView has it doesn't make the cut.

## Fundamentals, not a catalogue

Most of TradingView's hundred-odd indicators are variations on a few cores:

| Core | Variations it covers |
|---|---|
| A weighted average of a window (weights: flat, exponential, linear, volume, Wilder) | SMA, EMA, WMA, VWMA, RMA, DEMA/TEMA, Hull, ALMA, MA ribbons and crosses |
| Change over a window, normalised or smoothed | RSI, momentum, ROC, MACD, TRIX, TSI, CMO, Elder's Force |
| A centre ± k × dispersion | Bollinger, Keltner, envelopes, %B, band width |
| Rolling high and low | Donchian, Stochastic, Williams %R, Aroon, Ichimoku lines |
| True range, smoothed | ATR, ADX/DMI, SuperTrend, volatility stops |
| A running sum weighted by volume or sign | OBV, A/D, CVD, VWAP |

tradecaml ships those cores fast, incremental and allocation-free, and makes
them easy to compose. Going from a core to its n variations is the user's
job, a few lines each, not ours. We build a variation ourselves only when a
desk would use it as is, as with VWAP.

The same goes for the tooling around a study. One example is sweeping an
indicator's parameters into a table or surface to see how stable a setting is.
That should be possible to build on the framework. It shouldn't need a
hard-coded study of its own.

And it goes for everything else. If somebody could build a thing in an afternoon
from what we already ship, it is an example at most, never a library. An order
ticket, a limit gauge, a status light, a symbol search, a watchlist, a news list,
a position total and a size check are all like that. We build what they stand on,
where getting it right is the hard part. An order ticket is easy once something
knows what your orders could still do, so we build
[that](../src/working/README.md), and [the ticket](../examples/ticket_example.ml) is
an example.

## What we build

**Market microstructure and execution.** These are the views a desk watches
to see what the market is doing and how its own trading is going:

- Footprint, liquidity heatmap, session volume profile and TPO (done)
- The order book and the [`lob`](../src/lob/README.md) matching engine (done)
- VWAP (done), anchored VWAP, cumulative volume delta and order-book imbalance
- Spread and depth over time
- Markouts: how price moves after a fill, at 1 s, 10 s and 1 min
- Fill rates, inventory and P&L over time
- Theoretical price against market, realised volatility, and the spread or
  correlation between two instruments
- Latency histograms

**A charting framework, not a fixed catalogue.** Custom series and drawing
primitives, any time series (not only OHLCV), scatter, histogram, table and
matrix-heatmap panes, and
the `ta` building blocks exposed so users can compose their own studies:
rolling windows, EMA/RMA smoothing, rolling min/max, true range and standard
deviation. Bonsai gets the full API.

**Infrastructure that serious use depends on.** Real level-2 and trade feed
interfaces, error handling and retries, time zones and exchange calendars.

## What we don't build

- **The long tail of named oscillators.** Elder's Force Index, Woodies CCI, KST,
  Connors RSI, Ultimate Oscillator and the like are each a slightly different
  smoothing of price change or price change times volume. A desk that has
  every trade and the full book doesn't need a bar-level proxy for order flow.
- **Candlestick-pattern catalogues and pattern scanners.**
- **Technical Ratings, Moon Phases and similar.**
- **Pine-style signal strategies and backtests of chart rules.** Park and
  Irwin's review of the evidence (*Journal of Economic Surveys*, 2007) found
  that most positive results for technical trading rules suffer from data
  snooping, rules picked after the fact, and understated risk and costs.
  Tests that correct for data snooping in US futures found no profit over
  the previous 20 years.

Anyone who needs one of these can build it from the framework's building
blocks. The building-block API is still to come.

## Beyond charting

The same rule applies to the libraries that come after the chart: market-data
decoders (`feed`), an exchange simulator (`sim`), and options and vol (`vol`).
See the [roadmap](roadmap.md).

## Kept for compatibility

Renko, line break, Kagi, point & figure, Heikin-Ashi, Fibonacci retracements,
and the SMA, EMA, Bollinger, RSI and MACD indicators stay. That way, code
written against TradingView's `setChartType` and `createStudy` keeps working.
They get bug fixes, not new features. That means no box-size UI, no Renko wicks,
no P&F high/low method and no new brick types. A `createStudy` name outside
the supported set rejects its promise by design. Once the framework can
express them, they may move out of the core into examples built on it, or be
removed.
