[← all libraries](../../README.md#libraries)

# `md` · `tradecaml.md`

The market data model: what an instrument's prices mean, a tape of trades
with their aggressor side, level-2 depth and individual orders. These are the shapes the
ladder, tape, heatmap and footprint read. The library takes data from any
source: nothing here knows about a venue or a wire format.

[Run the example](../../examples/md_example.ml) with `scripts/build.sh @examples/runtest`.

```ocaml
open Md

let () =
  let es = Instrument.make ~symbol:"ES" ~tick:0.25 () in
  let d = Depth.create () in
  let feed = Md.Resync.create d in
  let level side price size = Resync.level feed side ~price:(Instrument.to_ticks es price) ~size in
  assert (Resync.wanted feed = 1);
  Resync.snapshot feed ~seq:40;
  level Bid 5000.00 12;
  level Ask 5000.25 4;
  Resync.commit feed;
  assert (Resync.synced feed && Resync.seq feed = 40);
  assert (Depth.best_bid d = 20_000 && Depth.best_ask d = 20_001);

  (* Update 41 went missing. Keep 42 until the snapshot arrives. *)
  Resync.diff feed ~first:42 ~last:42;
  level Ask 5000.25 0;
  Resync.commit feed;
  assert (not (Resync.synced feed) && Resync.wanted feed = 2);
  Resync.snapshot feed ~seq:41;
  level Bid 4999.50 30;
  level Ask 5000.25 4;
  level Ask 5000.50 7;
  Resync.commit feed;
  assert (Resync.synced feed && Resync.seq feed = 42);
  assert (Instrument.of_ticks es (Depth.best_bid d) = 4999.50);
  assert (Instrument.of_ticks es (Depth.best_ask d) = 5000.50);

  let retry = Retry.policy ~jitter:0.5 () in
  assert (Retry.at retry ~attempt:2 ~now:10. ~rand:0.5 = 11.5)
```

| Module | What it is | How it works |
|---|---|---|
| `Instrument` | Symbol, tick, lot, decimals; float ↔ ticks and lots | Round to nearest; NaN, infinite and out-of-range results raise, so every converted price is a valid `Depth` price. Decimals come from the tick when not given (0.25 → 2, 1/32 → 5). The record is `private`: only `make` builds one. |
| `Trades` | Time, price, size and side (`Buy`, `Sell`, `Unknown`) per trade | Four chunked [`Column`](../colstore/column.mli)s, like `Bars`: appending never copies, `prepend` puts history in front at the cost of the new trades only. `origin` falls by the number prepended. Times never decrease, but may repeat; a NaN time is rejected. `lower_bound` is a binary search taking a `float#`. |
| `Depth` | Size at each price, both sides, in ticks and lots | One power-of-two ring of ints per side, indexed by `price land mask`, written once for both sides with a direction (-1 for bids, +1 for asks). An update is one store; a price drifting within the ring allocates nothing. The best is kept on every change and found by scanning outwards when it empties. `next` walks levels in order. `changed_lo`/`changed_hi ~since:v` give the prices changed after version `v`, from a 64-entry log, so any number of readers each repaint only their own changes. |
| [`Orders`](orders.mli) | Live orders by id | A probing table of orders updates sparse `Depth` on each event. |
| [`Resync`](resync.mli) | Snapshot and diff sequencing | Apply absolute sizes in place. Buffer a contiguous chain in fixed arrays while waiting for a snapshot. |
| [`Session`](session.mli) | One instrument over a fallible connection | Own a `Resync`, watch stream activity and supervise snapshot requests and retries. |
| [`Retry`](retry.mli) | Reconnect policy in seconds | Multiply the base delay by the growth factor for each attempt, cap it, then subtract a random fraction. |

`Depth.create ()` bounds its memory with `max_span` (default 65,536 ticks): a side
holds the levels within that many ticks of its best. A stub bid at one
tick on a 0.01-tick market is dropped and counted by `dropped`, instead of
widening the ring to 20 million slots; an insert that improves the best by
that much evicts the levels it leaves behind. A side never exceeds
`8 * max_span` bytes.

## Following individual orders

[`Orders`](orders.mli) keeps one instrument's displayed orders. Look up
`side`, `price`, `qty` and `born` before applying a fill or a cancel by id.
The caller chooses `born`, for example the sequence number at entry.
A reduction preserves it. A replacement keeps the side and takes a fresh
tag, even when reusing the old id. From the [example](../../examples/itch_example.ml),
after adding 100 lots on bid 9 to an empty book:

```ocaml
  Orders.reduce b ~id:9 ~qty:25;
  assert (Orders.born b 9 = 1 && Orders.qty b 9 = 75);
  Orders.replace b ~id:9 ~new_id:10 ~price:123_500 ~qty:50 ~born:2;
  assert (Orders.born b 10 = 2 && not (Orders.mem b 9));
  assert (Depth.best_bid (Orders.depth b) = 123_500);
  Orders.execute b ~id:10 ~qty:50;
  assert (Depth.count (Orders.depth b) Bid = 0)
```

All ids and birth tags fit in an `int` (32 bits in the browser). Use
`mem` to test presence. Unknown ids, duplicate live ids, nonpositive
lots, reductions past zero, level totals above `max_int` and prices
outside ±(`max_int lsr 2`) raise `Invalid_argument` before mutation.
Execution and cancellation remove the order on exact depletion. There
is no matching, queue simulation or recovery from a missing event.

A linear-probing table stores four ints per bucket. The sign of quantity
records the side and zero marks a free bucket, leaving every id usable.
Deletion shifts entries back across the hole. Capacity follows the peak
live count, independent of the largest id or how long the stream runs.
Id lookup costs expected O(1).

Treat `Orders.depth` as read-only. It uses `Depth.create_sparse ()` so
even a distant price stays in the book until its orders leave. Each side
keeps sorted arrays of prices and sizes, best last. Search costs O(log n)
for n levels, adding or deleting a level can shift O(n) entries, and
reading a level by rank costs O(1). The ordinary change log still works.

## Keeping a book in sync

Give `Resync` sole write access to one book. A snapshot contains every
level. A diff covers an inclusive sequence range and gives the final
size at each price touched, including zero for removals. Replay can
therefore apply the whole diff even if the snapshot ends inside it.
Late diffs are ignored. A gap starts a new chain with the incoming diff.
The session never sorts messages or uncrosses prices.

Check `synced` before reading. A live diff writes directly to the book,
so it is unreadable from the header until `commit`. Commit complete
messages only. A second header interrupts an unfinished message.
An invalid level aborts the message and raises. A buffer overflow
discards incomplete data, and a span drop also prevents publication.
Choose a span large enough for the entire feed. On disconnect, call
`reset` and discard old traffic.

Fetch a snapshot initially and whenever the session is waiting and
`wanted` differs from the request last served. This includes interrupted
snapshots and snapshots too old to join the chain. Compare for inequality
because counters wrap. Sequence numbers must stay ordered without wrapping.
In the browser, rebase large venue ids to signed 32-bit ints.

### Venues

`Resync` names no venue: an adapter turns each protocol into sequence
ranges and absolute sizes. How five public feeds map onto it, from their
documentation in December 2026:

| Feed | Adapter steps and limits |
|---|---|
| [Binance Spot diff depth](https://github.com/binance/binance-spot-api-docs/blob/master/web-socket-streams.md#how-to-manage-a-local-order-book-correctly) | 1. Subscribe and buffer, saving the first U. 2. Fetch REST depth at S. Refetch for S below the initial U, even though Resync would accept U−1. Discard u ≤ S and check the initial bridge per the guide. 3. Supply the snapshot and remaining [U,u] absolute levels with zero deletes. Restart on U > previous u + 1. The capped snapshot leaves unchanged outer levels unknown. Require complete coverage of the book being advertised. |
| [Binance USDⓈ-M futures](https://developers.binance.com/en/docs/products/derivatives-trading-usds-futures/websocket-market-streams/How-to-manage-a-local-order-book-correctly) | 1. Buffer externally and fetch the bounded image. 2. Discard u < S and require U ≤ S ≤ u. Keep u = S for chaining even though its sizes are covered. 3. Require each pu to equal the preceding u, otherwise restart. After validation, encode the bridge as S+1 through u if it advances, then pu+1 through u for advancing messages, or use local ordinals. Raw U adjacency cannot prove the pu link. Same partial-depth caveat. |
| [Coinbase Exchange full](https://docs.cdp.coinbase.com/exchange/websocket-feed/channels#full-channel) and [sequencing](https://docs.cdp.coinbase.com/exchange/websocket-feed/overview#sequence-numbers) | 1. Queue per product, get a level-3 snapshot, aggregate resting orders and publish that image at S. 2. Skip through S. Check +1 before mutating an external order-ID map. Rebuild on a gap. 3. Translate each event n to [n,n] with final price totals. Include empty commits for events without a book change, e.g. received or done for a nonresting order. Raw order events cannot be fed directly. |
| [OKX incremental books](https://www.okx.com/docs-v5/en/#order-book-trading-market-data-ws-order-book-channel) | 1. Start from the channel snapshot (prevSeqId = −1). 2. Verify predecessor equality before every update. Ignore matching empty repeats. Map 10→15 to [11,15] with absolute sizes. 3. Restart on a mismatch. For a linked maintenance decrease such as 15→3, reset and resubscribe or use strictly growing local ordinals throughout. A raw decrease would look late. The documented checksum for books is deprecated. |
| [Kraken v2 book](https://docs.kraken.com/exchange/api-reference/spot-websocket-v2/book) and [checksum guide](https://docs.kraken.com/exchange/guides/websockets/book-checksum-v2) | 1. Take the subscribed image. 2. Stage updates in wire order, including repeated prices, truncate to subscribed depth and preserve decimal precision. 3. Verify the top-ten CRC32 before display, resubscribe on mismatch. No sequence range exists. Synthetic counters cannot detect omissions, and CRC does not certify deeper levels. A separate validator and explicit removals for truncated rows are needed. |

## Keeping one instrument live

[`Session`](session.mli) takes a clock, a venue, a book and a tape.
Run it on one event loop. In the [example](../../examples/session_example.ml)
the connection opens synchronously and delivers the image in the stream.

```ocaml
  let depth = Depth.create () and tape = Trades.create () in
  let session = Session.create clock { connect; snapshot = None } ~depth ~tape in
  Session.start session;
  assert (Session.status session = Live && Depth.best_bid depth = 100);
  Session.stop session;
  assert (Session.status session = Stopped && Trades.length tape = 1)
```

Read the book **only in `Live`**, between messages. The session can write
in place during a decoder. `on_status` reports transitions. Use the book
and tape versions for changes within a state. The tape survives retries
and stops. The adapter owns trade ordering, duplicates and gaps.

- Start goes from `Stopped` or `Failed` to `Connecting`. On open,
  `Syncing` waits for a complete image and replay. A gap hides the book
  again. With `snapshot = Some request` one request runs at a time.
  An image too old to join the buffer is retried with backoff. The
  **whole** wait for sync has one deadline (10 seconds by default),
  even with heartbeats or repeated inadequate images. Failure or timeout
  closes the link. Streamed images have the same deadline.
- The [spot adapter](../../test/md/binance_spot.ml) saves the buffered
  ranges to check the initial bridge. The [incremental channel
  adapter](../../test/md/okx_books.ml) checks predecessor ids even for
  empty repeats. Both take parsed fields and small ids, as in the
  [offline fixtures](../../test/md/test_session.ml).
- Book messages, trades and heartbeats refresh the stream clock. A
  separate snapshot reply cannot. After `stale_after` (default 15 seconds)
  of silence, show `Stale`. Another such interval forces a reconnect.
  This detects a silent transport. It cannot detect a stalled book channel
  if trades keep arriving on that connection.
- A close or decoder exception invalidates the link before cleanup.
  `Waiting` gives the reason and retry time in clock seconds. The default
  starts at 0.5 seconds, doubles up to 30 seconds and removes up to half
  the delay as jitter. Only stream activity after a full `stale_after`
  interval continuously live resets the retry count. A finite retry
  budget can end in `Failed`.
- Stop cancels everything. Start again for a new subscription. Nested
  callbacks run in order after the current event, so even a synchronous
  close waits for the disconnect handle. Stop disqualifies the old link
  immediately. A decoder already running finishes before a restart.

Session work per message is O(1) plus decoding, book updates, replay and
observer work. Dispatch closures, captured decoder arguments and boxed
clock values can allocate. Only nested events need queue cells. An alarm
checks the moving silence deadline without installing a timer per message.
Connections, requests, timers and failure reports allocate separately.
The allocation guarantees below apply to the underlying data operations.

## OxCaml here

- Release builds check `Retry.give_up` and every `Resync` operation except `create` for zero allocation.
- Every `Orders` operation except `create`, every `Depth` operation except `create`, `create_sparse` and `footprint`, `Trades.append`, `side` and `lower_bound`, and `Instrument.to_ticks` and `to_lots` are `[@zero_alloc]`, stated with `[@@zero_alloc]` in the interfaces and checked in release builds. `Trades.time`, `price` and `size` return a boxed float out of line, so they promise nothing; inlined, the box goes away.
- `md` has no `[@zero_alloc assume]` of its own. Buffer growth goes through [`Grow`](../colstore/grow.mli).
- `imbalance`, `microprice` and `lower_bound` take or return `float#`, so a call that isn't inlined boxes nothing. `imbalance` sums in floats. `cum` uses exact integer addition and raises on overflow.
- `type t : mutable_data`, as elsewhere in the repo.

## Tested and measured

- Run `scripts/build.sh @test/md/runtest @test/md/js/js` for native checks and the 32-bit Node run with a bundle guard.
- [Orders tests](../../test/md/test_orders.ml) compare each update with a map of orders and rebuild both sides from scratch. [The replay benchmark](../../bench/itch_bench.ml) measures decoding and applying events to one book per instrument with `scripts/bench.sh itch_bench`.
- [Session tests](../../test/md/test_session.ml) drive 4,000 deterministic schedules in both native code and Node. They compare live books with full venue history, deliver cancelled callbacks, check resource ownership and bound recovery after delivery resumes.
- [Resync tests](../../test/md/test_resync.ml) compare each published book with persistent venue maps over 500 streams. The channel drops, duplicates, reorders and truncates messages and disconnects. One clean diff followed by a requested current snapshot must recover the latest book.
- [Retry tests](../../test/md/test_retry.ml) compare random policies with repeated multiplication and probe non-finite inputs, tiny bases and extreme attempts.
- [Depth, Trades and Instrument tests](../../test/md/test_md.ml)
  - `Depth` against a naive book of two int maps that applies the span rule directly: 450 random streams of up to 400 sets, removals, clears and reader checkpoints, at spans of 4,096 and 65,536 and in sparse mode. The prices random-walk, sometimes jump 20,000 ticks and sometimes land 6,000 ticks out, so levels are dropped and evicted. After every step the two must agree on best bid and ask, the size at every price ever touched, `count`, `next` from every level, `level` k, `cum`, `imbalance`, `microprice`, `version`, `dropped`, and the exact changed range for readers at seven versions, including past the 64-entry log.
  - The span limit at its exact edge, a 20,000-tick drift on a side that never empties (the ring stays at 1,024 slots), a crypto-style stub at one tick, and the rejection of negative sizes, out-of-range prices and spans.
  - `Trades.lower_bound` against a linear scan, including repeated times; `prepend` against list concatenation, with `version` and `origin`; rejection of backwards and NaN times and of a tape prepended to itself.
  - `Instrument`: ticks and lots round-trip for nine ticks and five lots up to 2^40, off-grid prices round to the nearest tick, decimals come from the tick, and NaN, infinite and huge inputs raise.
  - Each check was confirmed to fail on a planted bug: an off-by-one in the span limit, in eviction and in the change log, a missing trim, a ring copy skipped on growth, and `next` started from the wrong price.
- [Benchmark](../../bench/md_bench.ml) with `scripts/bench.sh md_bench`. The `Resync` passes measure 100 ten-level diffs per batch, including headers and commits. Replay times only the snapshot commit. On an Apple M4 Pro, with 2M levels per pass, the means were 12.17 ns/level synced, 3.25 ns/level buffering and 10.93 ns/level replaying. Each pass counted 10 minor words in total and zero major words. The minor count was the same at 1M levels (`scripts/bench.sh md_bench 2000000`). In the 2M run, inlined `Retry.delay` took 6.0 ns/call over attempts 0–7, with 0.0000 minor words/call and no major words. Out of line its float arguments and result can box.
- Earlier measurements used a 4M-update depth feed around a drifting mid, on an M4 Pro. Three quarters of the updates are within 20 levels of the touch and the rest go out to 500. A quarter remove a level, and when the mid moves the crossed levels are removed. The first 2M warm the book and the last 2M are timed. A monotonic nanosecond clock times 100-op batches for the percentiles, then every op alone for the tail.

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
`Footprint.record` from these types, wiring the session into the second `Feed`
interface, and a calendar and a currency on `Instrument` (dropped until
something reads it).
