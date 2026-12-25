[← all libraries](../../README.md#libraries)

# `lob` · `tradecaml.lob`

A limit order book with price-time priority. Incoming orders trade at the
resting order's price, best price first and oldest order first at a price.
Trades accumulate in a reusable buffer until `clear_trades`.

From [the example](../../examples/lob_example.ml)

```ocaml
let book = Lob.create () in
let _ : int = Lob.limit book ~id:1 ~side:Sell ~price:10_050 ~qty:300 ~tif:Day in
let filled = Lob.limit book ~id:2 ~side:Buy ~price:10_060 ~qty:100 ~tif:Ioc in
assert (filled = 100);
assert (Lob.trades book = 1 && Lob.trade_price book 0 = 10_050);
assert (Lob.resting book 1 = 200)
```

## Orders and limits

- A `Day` order rests any unfilled lots. Its price in ticks must be
  strictly between `min_int` and `max_int`, even if it would fill immediately.
  The endpoints report empty bids and asks. `Ioc` drops any remainder and
  `Fok` trades all or nothing. Both accept the full range, so a buy at
  `max_int` or sell at `min_int` takes any price. A market order does the same.
- Ids can be any `int` and must be unique among resting orders. New orders
  take positive integer lots. Each price can hold up to `max_int` lots
  (2,147,483,647 under js_of_ocaml). Fill-or-kill subtracts from lots
  needed, so the sum across prices can be larger.
- A reduction at the same price keeps priority. An increase or price
  change requeues as a new day order. Amending to zero or less cancels.
  A missing id does nothing. Invalid orders raise `Invalid_argument`
  without changing the queues or trades.
- The [interface](lob.mli) gives the array capacity limits. Clear trades
  after consuming them to keep the buffer bounded.

## How it works

Each side stores its live prices in pages of 16 adjacent ticks. Each tick
has a head, tail and total lots. Orders live in flat arrays with links to
their FIFO neighbours and a stable level index. An empty page returns to
the pool immediately. Capacity tracks the peak number of orders, occupied
pages and buffered trades. Two orders a billion ticks apart need at most
two live pages. No price is evicted.

A sorted array holds the live page numbers, best last. Losing the best
price means checking at most 16 slots in the last live page. Fill-or-kill
and level queries walk that same index across gaps. A 64-entry cache per
side handles nearby prices. On a miss, binary search costs O(log P) for
P live pages. Inserting or removing an interior page shifts up to P
integers. This is the trade-off for a compact index with constant-time
removal at the best end.

The id table uses linear probing and backward-shift deletion. It stores
order slots, with -1 for empty, leaving every id available. Growth goes
through [Grow](../colstore/grow.mli). All operations except creation are
checked `[@zero_alloc]` in release builds.

## Tests and measurements

[The native tests](../../test/test_lob.ml) compare 300 streams of up to
400 operations against a list sorted for each match. They check fills,
trades, every live level and resting order after each operation, including
rejections. Separate cases exercise colliding ids, page reuse after sweeps
and allocation bounds for far prices. Run them and the
[32-bit Node checks](../../test/lob/js/lob_js.ml) together with
`scripts/build.sh @test/lob @test/lob/js/js`.

[The benchmark](../../bench/lob_bench.ml) replays four million operations
around a drifting mid, then repeats the same orders spaced 4,096 ticks
apart. The mix is 60% limits, 25% cancels, 10% amends and 5% market orders.
Each run starts with a fresh book. The second half starts with 169,253
resting orders. Measured on an Apple M4 Pro with
`scripts/bench.sh lob_bench 4000000`.

| Stream | Ladder | First 2M ns/op | Next 2M ns/op | Next 2M M ops/s | Next 2M p50 / p99 / worst ns | Minor words/op, first / next |
|---|---|---:|---:|---:|---:|---:|
| Drifting mid | Dense | 145 | 51 | 19.5 | 49 / 75 / 80 | 0.0020 / 0.0020 |
| Drifting mid | Paged | 49 | 43 | 23.3 | 42 / 58 / 71 | 0.0036 / 0.0021 |
| Sparse | Dense | 1,780 | 236 | 4.2 | 179 / 1,494 / 4,432 | 0.0020 / 0.0020 |
| Sparse | Paged | 64 | 58 | 17.2 | 57 / 76 / 161 | 0.0050 / 0.0020 |

These are single runs of the same benchmark before and after the change.
Percentiles are per-operation means in 1,000-operation batches. The
clock contributes about 0.002 minor words/op. `Gc.minor_words` excludes
large arrays allocated directly on the major heap. The separate allocation
test uses `Gc.allocated_bytes` to cover both heaps. It allows under 64 KiB
for four orders spanning the legal price range after creation and under
4 KiB for 10,000 subsequent cancel-and-replace cycles on both sides.

## Not yet

Self-trade prevention, iceberg or hidden quantity, stops, auctions and an
event stream for acknowledgements and cancels.
