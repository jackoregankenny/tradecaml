[← all libraries](../../README.md#libraries)

# `md` · `tradecaml.md`

The market data model: what an instrument's prices mean, a tape of trades
with their aggressor side, and a level-2 book. These are the shapes the
ladder, tape, heatmap and footprint read. The library takes data from any
source: nothing here knows about a venue or a wire format.

```ocaml
open Md

let es = Instrument.make ~symbol:"ES" ~tick:0.25 () in
let d = Depth.create () in
Depth.set d ~side:Bid ~price:(Instrument.to_ticks es 5000.00) ~size:12;
Depth.set d ~side:Bid ~price:(Instrument.to_ticks es 4999.50) ~size:30;
Depth.set d ~side:Ask ~price:(Instrument.to_ticks es 5000.25) ~size:4;
Instrument.of_ticks es (Depth.best_bid d);       (* 5000. *)
Depth.next d Bid (Depth.best_bid d);             (* 19_998, i.e. 4999.50 *)

(* A ladder keeps the version it last drew and repaints only the rows
   changed since; a recorder on the same book keeps its own version. *)
let drawn = Depth.version d in
Depth.set d ~side:Ask ~price:20_001 ~size:9;
(Depth.changed_lo d ~since:drawn, Depth.changed_hi d ~since:drawn);  (* 20_001, 20_001 *)

let tape = Trades.create () in
Trades.append tape ~time:1.7e9 ~price:5000.25 ~size:3. ~side:Buy;
Trades.lower_bound tape (Colstore.Float_u.of_float 1.7e9)  (* 0 *)
```

| Module | What it is | How it works |
|---|---|---|
| `Instrument` | Symbol, tick, lot, decimals; float ↔ ticks and lots | Round to nearest; NaN, infinite and out-of-range results raise, so every converted price is a valid `Depth` price. Decimals come from the tick when not given (0.25 → 2, 1/32 → 5). The record is `private`: only `make` builds one. |
| `Trades` | Time, price, size and side (`Buy`, `Sell`, `Unknown`) per trade | Four chunked [`Column`](../colstore/column.mli)s, like `Bars`: appending never copies, `prepend` puts history in front at the cost of the new trades only. Times never decrease, but may repeat; a NaN time is rejected. `lower_bound` is a binary search taking a `float#`. |
| `Depth` | Size at each price, both sides, in ticks and lots | One power-of-two ring of ints per side, indexed by `price land mask`, written once for both sides with a direction (-1 for bids, +1 for asks). An update is one store; a price drifting within the ring allocates nothing. The best is kept on every change and found by scanning outwards when it empties. `next` walks levels in order. `changed_lo`/`changed_hi ~since:v` give the prices changed after version `v`, from a 64-entry log, so any number of readers each repaint only their own changes. |

`Depth` bounds its memory with `max_span` (default 65,536 ticks): a side
holds the levels within that many ticks of its best. A stub bid at one
tick on a 0.01-tick market is dropped and counted by `dropped`, instead of
widening the ring to 20 million slots; an insert that improves the best by
that much evicts the levels it leaves behind. A side never exceeds
`8 * max_span` bytes.

`Depth` stores what the feed says. It never uncrosses itself, and it
doesn't detect sequence gaps. That is the job of the feed session (phase 1
of the [roadmap](../../docs/roadmap.md)).

## OxCaml here

- Every `Depth` operation except `create` and `footprint`, `Trades.append`, `side` and `lower_bound`, and `Instrument.to_ticks` and `to_lots` are `[@zero_alloc]`, stated with `[@@zero_alloc]` in the interfaces and checked in release builds. `Trades.time`, `price` and `size` return a boxed float out of line, so they promise nothing; inlined, the box goes away.
- `md` has no `[@zero_alloc assume]` of its own. The ring's growth goes through [`Grow`](../colstore/grow.mli), whose two calls are the assumed ones.
- `imbalance`, `microprice` and `lower_bound` take or return `float#`, so a call that isn't inlined boxes nothing. `cum` and `imbalance` sum in floats, so a deep book can't wrap a 32-bit int in the browser.
- `type t : mutable_data`, as elsewhere in the repo.

## Tested and measured

- **Property tests** ([test/md/test_md.ml](../../test/md/test_md.ml)), 12 tests:
  - `Depth` against a naive book of two int maps that applies the span rule directly: 300 random streams of up to 400 sets, removals, clears and reader checkpoints, at spans of 4,096 and 65,536. The prices random-walk, sometimes jump 20,000 ticks and sometimes land 6,000 ticks out, so levels are dropped and evicted. After every step the two must agree on best bid and ask, the size at every price ever touched, `count`, `next` from every level, `level` k, `cum`, `imbalance`, `microprice`, `version`, `dropped`, and the exact changed range for readers at seven versions, including past the 64-entry log.
  - The span limit at its exact edge, a 20,000-tick drift on a side that never empties (the ring stays at 1,024 slots), a crypto-style stub at one tick, and the rejection of negative sizes, out-of-range prices and spans.
  - `Trades.lower_bound` against a linear scan, including repeated times; `prepend` against list concatenation, with `version`; rejection of backwards and NaN times and of a tape prepended to itself.
  - `Instrument`: ticks and lots round-trip for nine ticks and five lots up to 2^40, off-grid prices round to the nearest tick, decimals come from the tick, and NaN, infinite and huge inputs raise.
  - Each check was confirmed to fail on a planted bug: an off-by-one in the span limit, in eviction and in the change log, a missing trim, a ring copy skipped on growth, and `next` started from the wrong price.
- **Benchmark** ([bench/md_bench.ml](../../bench/md_bench.ml)): a 4M-update depth feed around a drifting mid, on an M4 Pro. Three quarters of the updates are within 20 levels of the touch and the rest go out to 500. A quarter remove a level, and when the mid moves the crossed levels are removed. The first 2M warm the book and the last 2M are timed. A monotonic nanosecond clock times 100-op batches for the percentiles, then every op alone for the tail.

  | 2M ops each | Mean | 100-op batches p50 / p99 | One op p99.9 | Allocation |
  |---|---|---|---|---|
  | `Depth.set` (~400 bid and ~700 ask levels) | 10.3–10.5 ns | 10 / 14 ns | 42–84 ns | 0 minor; one ring growth (4k words) |
  | `Depth.set`, levels 75 ticks apart | 12.0–12.6 ns | 11–12 / 21–33 ns | 167 ns | 0 |
  | `set` + `cum 10` both sides + `imbalance ~levels:10` | 71–72 ns | 69–70 / 106–128 ns | 250 ns | 0 minor |
  | `set` + 30 levels a side by `next` | 290–310 ns | 283–307 / 423–449 ns | 0.7–1.1 µs | 0 minor |
  | the same by `level k` | 1,038–1,054 ns | 1,021–1,048 / 1,360–1,790 ns | 4–20 µs | 0 minor |
  | `to_ticks` + `to_lots` + `set` from floats | 12.5–12.9 ns | 12 / 18–28 ns | 42 ns | 0 minor |
  | `Trades.append` | 12–14.5 ns | 8 / 115–140 ns | 84–125 ns | chunk growth only (0.001 minor words/op) |
  | `Trades.lower_bound`, 2M trades, random times | 197–204 ns | 188–195 / 316–342 ns | 0.7–10 µs | 0 |

  The worst single op in each run is 20–300 µs: the OS taking the core or a major GC slice, at the clock's 42 ns resolution. The first cut's window (re-centred instead of a ring) was 9.6–9.9 ns per `set` and 63.5–65.3 ns for the read mix, interleaved in the same session. The ring costs a mask per access and buys bounded memory, a drift that allocates nothing, and any number of change readers. Timings move with the machine's load and heat: compare binaries interleaved in one session.

## Interview topics it exercises

Order-book representations (array ladder versus tree versus hash); keeping
the best price under removals; power-of-two rings and bounded memory under
hostile input; version-keyed change logs for many readers; microprice and
book imbalance as short-term predictors; columnar storage and binary
search on a time column; tick and lot arithmetic, rounding and 32-bit
limits.

## Not yet

`Depth.of_lob` and a `Lob` → `Depth` sync, `Book.record` and
`Footprint.record` from these types, the second `Feed` interface with gap
handling, and a calendar and a currency on `Instrument` (dropped until
something reads it).
