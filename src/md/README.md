[← everything in tradecaml](../../README.md#libraries)

# `md`: keep live prices and orders up to date

Keep a list of trades and an order book, the amounts waiting to buy and sell at each
price. It spots missing updates and can reconnect. You supply the connection and translate
your exchange’s messages.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.md` to
`libraries` in your `dune` file.

[This example](../../examples/md_example.ml) starts with a snapshot, the whole book at
message 40. Update 41 goes missing. The book saves 42 and applies it when a snapshot
at 41 arrives. Run `scripts/build.sh @examples/runtest` to try it.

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

| Name | What it does |
|---|---|
| [`Instrument`](instrument.mli) | Converts prices and amounts into ticks and lots for one stock or other item |
| [`Trades`](trades.mli) | Keeps a tape, the list of trades in time order |
| [`Depth`](depth.mli) | Keeps the amount waiting at each price to buy (bid) or sell (ask) |
| [`Orders`](orders.mli) | Tracks individual visible orders by id and adds them up at each price |
| [`Resync`](resync.mli) | Spots missing messages and saves updates until a new snapshot arrives |
| [`Session`](session.mli) | Keeps one book and tape going through gaps and lost connections |
| [`Retry`](retry.mli) | Works out how long to wait before trying again |

## Prices, amounts and trades

A tick is one price step. A lot is one step in the amount you can trade. Use
`Instrument.make` to name the item and set both steps, which must be above zero. `to_ticks`
and `to_lots` round to the nearest step and reject `NaN`, infinity and results outside the
allowed range. Unless you specify decimal places, a tick of 0.25 gives two and 1/32 gives
five.

Give `Trades` the time, price, amount and which side started the trade (`Buy`, `Sell` or
`Unknown`). Times can repeat but can’t go backwards or be `NaN`. Four
[columns](../colstore/column.mli) let you append or `prepend` older trades without copying
the rest. `origin` falls by the number added in front. `lower_bound` finds the first
trade at or after a time.

## Choose how much of the book to keep

`Depth.set` takes the new total at a price. Zero removes it. Each side remembers its best
price and looks outwards for the next when that one goes. Use `next` to walk prices in
order. Each reader can keep its own version and ask `changed_lo` and `changed_hi` what to
redraw. The log remembers 64 changes.

| Create with | What happens when prices are far apart |
|---|---|
| `Depth.create ()` | Keeps a span of `max_span` ticks per side from the best price, 65,536 by default. It rounds the span up to a power of two and uses at most `8 * max_span` bytes per side for prices |
| `Depth.create_sparse ()` | Keeps every price. Reading by rank takes the same time however many prices there are. Adding or removing a price can move the rest |

The first drops anything too far behind. A better price can push old ones out. `dropped`
counts both. That way a tiny bid at one tick in a market with 0.01 ticks needn’t cost
20 million slots. **For a complete feed choose a span wide enough for all of it.**

## Follow individual orders

Use `mem` to check an id. Read `side`, `price`, `qty` and `born` before reporting a trade
or cancellation. You set `born`, for example to the message number when the order arrived.
A reduction keeps it. A replacement keeps the side and takes a fresh tag even if you
reuse the id. In [this example](../../examples/itch_example.ml) order 9 starts as a bid
for 100 shares.

```ocaml
  Orders.reduce b ~id:9 ~qty:25;
  assert (Orders.born b 9 = 1 && Orders.qty b 9 = 75);
  Orders.replace b ~id:9 ~new_id:10 ~price:123_500 ~qty:50 ~born:2;
  assert (Orders.born b 10 = 2 && not (Orders.mem b 9));
  assert (Depth.best_bid (Orders.depth b) = 123_500);
  Orders.execute b ~id:10 ~qty:50;
  assert (Depth.count (Orders.depth b) Bid = 0)
```

Trading or cancelling the last lot removes the order. Treat `Orders.depth` as read-only.
It keeps even distant prices. Space for orders depends on the most live at once, regardless
of id size or how long you run.

Ids and tags must fit an `int` (32 bits in the browser). Unknown ids, duplicate live ids,
non-positive amounts, taking off too much, totals over `max_int` at a price or prices
outside ±(`max_int lsr 2`) raise `Invalid_argument` before anything changes. `Orders`
doesn’t match orders, work out queue positions or recover missing events.

## Recover after a gap

Give `Resync` sole control of writing the book. Each update (`diff`) covers a range of
message numbers including both ends. Send the **final total** at every affected price,
including zero for removals. Then even if the snapshot ends partway through an update,
it’s safe to apply the whole update. Late updates are ignored. A gap starts a fresh
chain with the incoming update. Nothing sorts messages or fixes a buy price above a sell price.

1. Fetch a snapshot at the start. While waiting, request another whenever `wanted` differs
   from the last request served. This includes interrupted snapshots and ones too old to
   join the saved updates. Compare for inequality because this counter wraps.
2. Start each message with `snapshot` or `diff`. Call `level` once for each price in it, then
   `commit` when you have the whole message. An empty update still needs `commit`. Never
   commit a message that was cut short. **Read only when `synced` is true, between
   messages.** Live updates change the book in place from the header onwards.
3. A second header interrupts unfinished work. An invalid price or amount stops the message
   and raises an exception, unless the message was being ignored anyway. Running out of
   buffer space discards incomplete data. Dropping a price outside the span also prevents
   publication.
4. On disconnect call `reset` and discard old traffic. Message numbers must stay in order
   and never wrap. A browser’s `int` has 32 bits, so take the same starting number away from
   every exchange message number to make them fit. Call `reset` before you change it.

## Keep a connection open

Run `Session` on one event loop. Give it a clock, your exchange adapter, a book and a tape.
[This example](../../examples/session_example.ml) opens immediately and gets the snapshot
on the same stream.

```ocaml
  let depth = Depth.create () and tape = Trades.create () in
  let session = Session.create clock { connect; snapshot = None } ~depth ~tape in
  Session.start session;
  assert (Session.status session = Live && Depth.best_bid depth = 100);
  Session.stop session;
  assert (Session.status session = Stopped && Trades.length tape = 1)
```

**Read the book only in `Live`, between messages.** `on_status` reports changes of state.
Use book and tape versions for changes within a state. The tape survives retries and stops.
Your adapter handles trade order, duplicates and gaps.

| State | What happens |
|---|---|
| `Connecting` | `start` opens a connection from `Stopped` or `Failed` |
| `Syncing` | Waits for a complete snapshot and catches up. A gap hides the book again |
| `Live` | You can show the book |
| `Stale` | No book message, trade or heartbeat for `stale_after` (15 seconds by default). Another such wait forces a reconnect |
| `Waiting` | Gives the reason for disconnecting and when to retry in clock seconds |
| `Failed` | A limit on retries can stop the session here |
| `Stopped` | `stop` cancels everything. Start again for a new subscription |

With `snapshot = Some request` only one request runs at a time. Old snapshots cause
another try after a delay. **The whole wait has one deadline**, 10 seconds by default,
including streamed snapshots. Heartbeats and repeated old snapshots don’t extend it.
Failure or timeout closes the connection.

A separate snapshot reply doesn’t count as stream activity. Trades can keep the connection
looking healthy even if book updates have stopped.

A close or decoding error invalidates the connection before cleanup. By default retries
start at 0.5 seconds, double up to 30 seconds, then subtract a random amount up to half
that wait. Only activity after a full `stale_after` interval continuously live resets
the count. You can set the starting delay, multiplier, cap and random fraction.

Events raised inside a callback run in order after the current event, so even an immediate
close waits until it can disconnect. Stopping rules out the old connection straight away.
A decoder already running finishes before a restart.

## Translate an exchange feed

These guides reflect the exchanges’ documentation in December 2026. `S` is the snapshot
number. `U` and `u` are the first and last numbers of an update. The
[Binance Spot](../../test/md/binance_spot.ml) and [OKX](../../test/md/okx_books.ml)
examples take fields you’ve already read and small ids, as in the
[offline tests](../../test/md/test_session.ml).

### [Binance Spot diff depth](https://github.com/binance/binance-spot-api-docs/blob/master/web-socket-streams.md#how-to-manage-a-local-order-book-correctly)

Subscribe and save updates and the first `U`. Fetch the book over REST. Fetch again
if `S` is below that `U`, even though `Resync` accepts `U − 1`. Skip `u ≤ S` and check
the first overlap as the guide requires. Send the snapshot and remaining ranges with
final sizes. Restart if `U` exceeds the previous `u` plus one.

Both Binance snapshots have a depth limit. Unchanged prices outside it are unknown.
Only promise the part of the book you can cover completely.

### [Binance USDⓈ-M futures](https://developers.binance.com/en/docs/products/derivatives-trading-usds-futures/websocket-market-streams/How-to-manage-a-local-order-book-correctly)

Save updates yourself while fetching the snapshot. Skip `u < S`. Require `U ≤ S ≤ u`.
Keep `u = S` to check the chain even though its amounts are covered. Each `pu` must
equal the previous `u`. Otherwise restart. `U` alone can’t prove that link.

After checking, number the first advancing update from `S + 1` to `u`, then each advancing
update from `pu + 1` to `u`. Or number the checked updates yourself.

### [Coinbase Exchange full](https://docs.cdp.coinbase.com/exchange/websocket-feed/channels#full-channel) and [sequencing](https://docs.cdp.coinbase.com/exchange/websocket-feed/overview#sequence-numbers)

Queue messages per product. Fetch a level-3 snapshot (individual orders), add them up
by price and publish at `S`. Skip through `S`. Check for an increase of exactly one
before changing your own list of order ids. Rebuild on a gap. Translate each event `n`
to `[n,n]` with final totals. Commit even empty changes, such as a received or finished
order that never waited. You can’t pass raw order events straight in.

### [OKX incremental books](https://www.okx.com/docs-v5/en/#order-book-trading-market-data-ws-order-book-channel)

Start at the channel snapshot (`prevSeqId = −1`). Check the previous id every time,
even on empty repeats. Ignore matching empty repeats. For a change from 10 to 15 use
`[11,15]` with final sizes. Restart on a mismatch. For a linked drop from 15 to 3
during maintenance, reset and subscribe again or use increasing local numbers throughout.
A raw drop looks late. The documented book checksum is deprecated.

### [Kraken v2 book](https://docs.kraken.com/exchange/api-reference/spot-websocket-v2/book) and [checksum guide](https://docs.kraken.com/exchange/guides/websockets/book-checksum-v2)

Start with the subscribed snapshot. Apply changes in arrival order, even repeated prices,
to a temporary book. Keep decimal precision and trim to the subscribed depth. Check the
CRC32 checksum of the top ten before display and subscribe again if it differs. There
are no message numbers. Local counters can’t detect gaps and the checksum says nothing
about deeper prices. Check separately and explicitly remove trimmed rows.

## Limits and tests

There’s no direct link from `Lob` into `Depth`, recording into `Book` or `Footprint`,
or connection from `Session` to the second `Feed` interface. `Instrument` doesn’t include
a calendar or currency.

Run `scripts/build.sh @test/md/runtest @test/md/js/js` for native and 32-bit Node checks.

| Tests | What they compare |
|---|---|
| [Orders](../../test/md/test_orders.ml) | Rebuild both sides from a simple map of orders by id after each change |
| [Session](../../test/md/test_session.ml) | 4,000 repeatable schedules on both platforms against full history, including cancelled callbacks, cleanup and timely recovery |
| [Resync](../../test/md/test_resync.ml) | 500 streams with missing, repeated, out-of-order and partial messages and disconnects. One clean update and a requested current snapshot must recover |
| [Retry](../../test/md/test_retry.ml) | Random settings against repeated multiplication, including tiny delays, invalid numbers and extreme retry counts |
| [Depth](../../test/md/test_md.ml) | 450 runs of up to 400 changes against two simple maps of prices, at spans of 4,096 and 65,536 and with all prices kept. Check prices, amounts, totals and changes for seven readers even beyond the log |
| [Trades and Instrument](../../test/md/test_md.ml) | Time searches against a scan, history against joined lists, rounding and conversions for nine price steps and five lot sizes up to 2⁴⁰ |

Tests include 20,000-tick jumps, prices 6,000 ticks out and a drift of 20,000 ticks
within 1,024 slots. They caught six mistakes put in on purpose.

## Speed

[Time a full replay](../../bench/itch_bench.ml) with `scripts/bench.sh itch_bench`.
For the [book tests](../../bench/md_bench.ml) run `scripts/bench.sh md_bench` for
two million timed changes or `scripts/bench.sh md_bench 2000000` for one million.

On an Apple M4 Pro, batches of 100 updates of ten prices each took 12.17 ns per price
live, 3.25 ns saving updates and 10.93 ns replaying. Replay times only the snapshot
commit. Each two-million pass used 10 words of small-object memory and none in the
large-object space, the same small count as at one million. `Retry.delay` took 6.0 ns
per call for attempts 0–7, with 0.0000 small words per call and no large ones when the
compiler put it directly in the calling code.

The earlier M4 Pro test made four million changes around a moving price. Three quarters
fell within 20 levels of the best price, the rest up to 500 away. A quarter removed a
price. It removed crossed prices as the middle moved. The first two million warmed up.
The next two million gave these times. p50, p99 and p99.9 are the times within which
50%, 99% and 99.9% finished. Minor words count memory for small objects.

| 2M ops each | Mean | 100-op batches p50 / p99 | One op p99.9 | Allocation |
|---|---|---|---|---|
| `Depth.set` (~400 bid and ~700 ask levels) | 10.3–10.5 ns | 10 / 14 ns | 42–84 ns | 0 minor, one growth of 4k words |
| `Depth.set`, levels 75 ticks apart | 12.0–12.6 ns | 11–12 / 21–33 ns | 167 ns | 0 |
| `set` + `cum 10` both sides + `imbalance ~levels:10` | 71–72 ns | 69–70 / 106–128 ns | 250 ns | 0 minor |
| `set` + 30 levels a side by `next` | 290–310 ns | 283–307 / 423–449 ns | 0.7–1.1 µs | 0 minor |
| the same by `level k` | 1,038–1,054 ns | 1,021–1,048 / 1,360–1,790 ns | 4–20 µs | 0 minor |
| `to_ticks` + `to_lots` + `set` from floats | 12.5–12.9 ns | 12 / 18–28 ns | 42 ns | 0 minor |
| `Trades.append` | 12–14.5 ns | 8 / 115–140 ns | 84–125 ns | chunk growth only (0.001 minor words/op) |
| `Trades.lower_bound`, 2M trades, random times | 197–204 ns | 188–195 / 316–342 ns | 0.7–10 µs | 0 |

The clock steps in 42 ns. The slowest calls took 20–300 µs, including possible pauses
for memory cleanup or other programs. An earlier version that moved the whole price
window took 9.6–9.9 ns per `set` and 63.5–65.3 ns with reads in alternating runs.
Alternate versions on the same machine as load and heat affect timings.

The current book reuses space as prices drift. The release compiler checks these calls
for new memory use apart from [growth](../colstore/grow.mli).

| Module | Calls checked |
|---|---|
| `Orders`, `Resync` | All except `create` |
| `Depth` | All except `create`, `create_sparse` and `footprint` |
| `Trades` | `append`, `side`, `lower_bound` |
| `Instrument` | `to_ticks`, `to_lots` |
| `Retry` | `give_up` |

`cum` adds whole numbers and raises on overflow. `imbalance` adds in floating point.
Reading trade numbers and calculating retry delays can use extra memory when called
separately. Session callbacks, timers, connections and errors can also use memory.
