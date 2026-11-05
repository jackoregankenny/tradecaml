[← all libraries](../../README.md#libraries)

# `lob` · `tradecaml.lob`

A limit order book and matching engine with price-time priority. It
handles limit (day, IOC, FOK), market, cancel and amend orders, and
allocates nothing once warmed up.

```ocaml
let b = Lob.create () in
ignore (Lob.limit b ~id:1 ~side:Sell ~price:10_050 ~qty:300 ~tif:Day);
let filled = Lob.limit b ~id:2 ~side:Buy ~price:10_060 ~qty:100 ~tif:Ioc in
(* filled = 100: one trade at 10_050, the resting order's price *)
assert (Lob.trade_price b 0 = 10_050 && Lob.resting b 1 = 200)
```

| Piece | How it works |
|---|---|
| Orders | A pool of flat int arrays (id, qty, price, side, next, prev) with a free list. A slot is reused as soon as its order leaves the book. |
| Price levels | A ladder per side indexed by `price - lo`. Each level is the head and tail of a FIFO doubly linked through the pool, plus its total quantity. The ladder widens at either end for new prices. |
| Best prices | Kept on every change. When the best level empties, the next one is found by scanning the ladder, which is short in a busy book. |
| Ids | Open addressing with linear probing. Deletion shifts back the rest of the run, so there are no tombstones and no rehash in steady state. |
| Trades | Written into a reusable buffer (taker, maker, price, qty) rather than reported through a callback, because calling a closure could allocate. |
| Amend | Reducing quantity at the same price keeps queue priority. A new price or more quantity re-queues at the back, and trades if it crosses. |

## OxCaml here

- Every operation (`limit`, `market`, `cancel`, `amend`, matching, the id table, level scans and queries) is `[@zero_alloc]`, checked in release builds. Injecting a single `ref` into `record` fails the build.
- Growth (the pool, the ladder, the id table, the trade buffer) is in four `[@zero_alloc assume] [@inline never]` slow paths. They go through [`Grow`](../colstore/grow.mli), like the chart's storage.
- `type t : mutable_data`, as elsewhere in the repo.

## Tested and measured

- **Property test** ([test/test_lob.ml](../../test/test_lob.ml)): 300 random streams of up to 400 orders each are run against a deliberately naive book, a list matched by sorting. After every operation the two must agree on the quantity filled, every trade (taker, maker, price and qty, in order), best bid and ask, depth at every price, the first levels, and every resting order's quantity. The streams include crossing limits, IOC, FOK, market orders, cancels of live and dead ids, amends, prices far off the ladder, and a 16-order starting capacity to force growth. Writing it caught two bugs: a market order spinning forever on an empty side, and the ladder's first widening.
- **Benchmark** ([bench/lob_bench.ml](../../bench/lob_bench.ml)): 4M orders around a drifting mid (60% limits with a quarter crossing, 25% cancels, 10% amends, 5% market orders), on an M4 Pro.

  | | Throughput | Mean | 1,000-order batches p50 / p99 / worst | Book allocation |
  |---|---|---|---|---|
  | Warm-up (first 2M, book growing) | 6 M ops/s | 165 ns | 48 / 220 / 115,000 ns | growth only |
  | Steady state (next 2M, 169k resting) | 12–14 M ops/s | 72–84 ns | 66 / 240 / 430 ns | 0 words |

  The 0.002 words/op the benchmark prints is its own clock: one boxed float per 1,000-order batch.

## Interview topics it exercises

Price-time priority; order types and time in force; intrusive linked lists
and object pools; open addressing with backward-shift deletion; keeping the
best price under deletes; latency versus throughput, and why the worst case
matters.

## Not yet

Self-trade prevention, iceberg/hidden quantity, stop orders, auctions, and
an event stream for acknowledgements and cancels (only trades are
reported).
