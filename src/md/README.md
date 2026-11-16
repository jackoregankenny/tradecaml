[← all libraries](../../README.md#libraries)

# `md` · `tradecaml.md`

The market data model: what an instrument's prices mean, a tape of trades
with their aggressor side, and a level-2 book. These are the shapes the
ladder, tape, heatmap and footprint read. The library takes data from any
source: nothing here knows about a venue or a wire format.

```ocaml
let es = Instrument.make ~symbol:"ES" ~tick:0.25 () in
let d = Depth.create () in
Depth.set d ~side:Bid ~price:(Instrument.to_ticks es 5000.00) ~size:12;
Depth.set d ~side:Ask ~price:(Instrument.to_ticks es 5000.25) ~size:4;
(* best_bid = 20_000, microprice leans to the ask: 20_000.75 ticks *)
Instrument.of_ticks es (Depth.best_bid d)  (* 5000. *)
```

| Module | What it is | How it works |
|---|---|---|
| `Instrument` | Symbol, tick, lot, decimals, currency; float ↔ ticks and lots | Round to nearest. Decimals come from the tick when not given (0.25 → 2, 1/32 → 5). |
| `Trades` | Time, price, size and side (`Buy`, `Sell`, `Unknown`) per trade | Four chunked [`Column`](../colstore/column.mli)s, like `Bars`: appending never copies, `prepend` puts history in front at the cost of the new trades only. Times never decrease, but may repeat. `lower_bound` is a binary search taking a `float#`. |
| `Depth` | Size at each price, both sides, in ticks and lots | One flat int array per side, indexed by `price - base` over a window around the levels in use. The code for a side is written once, with a direction (-1 for bids, +1 for asks) wherever the sides differ. An update is an array store. The best price is kept on every change, and found by scanning outwards when the best level empties. `dirty_lo`/`dirty_hi` give the price range changed since `clean`, so a ladder repaints only those rows. |

`Depth` stores what the feed says. It never uncrosses itself, and it
doesn't detect sequence gaps. That is the job of the feed session (phase 1
of the [roadmap](../../docs/roadmap.md)).

## OxCaml here

- Every `Depth` operation (`set`, `clear`, best prices, `size`, `level`, `cum`, `imbalance`, `microprice`, `clean`) is `[@zero_alloc]`, checked in release builds. So are `Trades.append` and `Trades.lower_bound`.
- `imbalance` and `microprice` return `float#`, so a call that isn't inlined boxes nothing.
- When a price leaves a side's window, the window is re-centred on the levels still present and regrown. That is the only allocation, one `[@zero_alloc assume] [@inline never]` slow path through [`Grow`](../colstore/grow.mli). Because it re-centres instead of only widening, a price that walks a long way doesn't pin memory once the feed removes the levels behind it.
- `type t : mutable_data`, as elsewhere in the repo.

## Tested and measured

- **Property tests** ([test/md/test_md.ml](../../test/md/test_md.ml)):
  - `Depth` against a naive book of two int maps: 300 random streams of up to 400 sets, removals, clears and cleans. The prices random-walk and sometimes jump 20,000 ticks, which forces regrowth. After every step the two must agree on best bid and ask, the size at every price ever touched, `level` k (including past the end), `cum`, `imbalance` and `microprice`. The dirty range must cover every price whose size changed, and be empty when none did.
  - A 20,000-step walk with ten levels a side: the price moves more than 5,000 ticks and the window stays at its minimum size.
  - `Trades.lower_bound` against a linear scan, including repeated times; `prepend` against list concatenation, with `version`; rejection of times that go backwards.
  - `Instrument`: ticks and lots round-trip for nine tick sizes, off-grid prices round to the nearest tick, and decimals are derived from the tick.
- **Benchmark** ([bench/md_bench.ml](../../bench/md_bench.ml)): 4M updates on an M4 Pro around a drifting mid. Three quarters are within 20 ticks of the touch and the rest go out to 500. A quarter remove a level. When the mid moves, the crossed levels are removed.

  | | Mean | 1,000-update batches p50 / p99 / worst | Allocation |
  |---|---|---|---|
  | `Depth.set`, warm-up (first 2M) | 10 ns | 10 / 13–16 / 38–77 ns | regrowth only |
  | `Depth.set`, steady state (~400 bid and ~700 ask levels) | 9.4–10.4 ns | 9–10 / 13–21 / 46–58 ns | 0 minor words; regrowth (2k words) as the mid walked |
  | `set` + `cum 10` both sides + `imbalance ~levels:10` | 65–68 ns | 65–69 / 90–101 / 182 ns | 0 words |

  Timings move with the machine's load and heat by more than any change here: compare binaries interleaved in one session.

## Interview topics it exercises

Order-book representations (array ladder versus tree versus hash); keeping
the best price under removals; microprice and book imbalance as short-term
predictors; dirty-range invalidation for rendering; columnar storage and
binary search on a time column; tick and lot arithmetic and rounding.

## Not yet

`Depth.of_lob` and a `Lob` → `Depth` sync, `Book.record` and
`Footprint.record` from these types, the second `Feed` interface with gap
handling, and a calendar on `Instrument`. A level parked very far from the
touch (a stale bid at one tick) widens the window to cover it; a cap that
drops such levels is not implemented.
