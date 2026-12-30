[← everything in tradecaml](../../README.md#libraries)

# `lob`: match buyers and sellers

Give it orders to buy and sell. It matches the best prices first. At the same price,
the oldest order goes first and the trade uses the price of the order already waiting.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.lob` to
`libraries` in your `dune` file.

In [this example](../../examples/lob_example.ml) the buyer would pay 10,060, but gets
100 at 10,050. The seller still has 200 waiting.

```ocaml
let book = Lob.create () in
let _ : int = Lob.limit book ~id:1 ~side:Sell ~price:10_050 ~qty:300 ~tif:Day in
let filled = Lob.limit book ~id:2 ~side:Buy ~price:10_060 ~qty:100 ~tif:Ioc in
assert (filled = 100);
assert (Lob.trades book = 1 && Lob.trade_price book 0 = 10_050);
assert (Lob.resting book 1 = 200)
```

| Name | What it does |
|---|---|
| [`Lob`](lob.mli) | Keeps the waiting orders, matches new ones and records the trades |

Read the trades, then call `clear_trades` so it can reuse the space. Otherwise they keep
piling up.

## Choose what happens to the rest of an order

Use whole numbers of ticks for prices and lots for amounts. A tick is the smallest price
step. A lot is one unit of what you trade.

| Order | What trades now | What happens to the rest |
|---|---|---|
| `limit` with `Day` | As much as possible at your price or better | Waits at your price |
| `limit` with `Ioc` (immediate or cancel) | As much as possible at your price or better | Cancelled |
| `limit` with `Fok` (fill or kill) | All at your price or better, or nothing | Cancelled |
| `market` | As much as possible at any price | Cancelled |

Reduce an order at the same price and it keeps its place. Increase it or change the price
and it becomes a new `Day` order. It trades straight away if it can and anything left joins
the back of the queue. Set the amount to zero or less to cancel. Changing a missing order
does nothing.

## Limits

- Give each new order a positive number of lots and any `int` id that no waiting order uses.
- A `Day` price must be strictly between `min_int` and `max_int`, even if it would all trade
  at once. Those values mean there are no buyers and no sellers respectively. `Ioc` and
  `Fok` accept both. Buy at `max_int` or sell at `min_int` to accept any price.
- Each price can hold up to `max_int` lots (2,147,483,647 in JavaScript). `Fok` counts down
  what it still needs, so the total across prices can be larger.
- See [`create`](lob.mli) for limits on orders and trades. Invalid orders raise
  `Invalid_argument` and leave both the queues and recorded trades alone.

It can match two of your own orders. It doesn’t support orders that hide some or all of
their size, stop orders that wait for a trigger price, or auctions. There’s no stream
of messages to tell you about accepted or cancelled orders.

## How it handles big gaps in prices

Each side stores prices in groups of 16 adjacent ticks called pages. Even a billion ticks
apart, two orders need at most two pages. It reuses empty pages straight away and never
throws out a price. Space depends on the most orders, pages and unread or uncleared
trades it has held.

The best page comes last in a sorted list. Finding the next best price takes at most 16
checks in the last remaining page. To count lots or check a `Fok` order, it skips gaps. Each
side has 64 slots for remembering where it found a page. If the page isn’t there, it searches
the sorted list, halving the search area at each step. Adding or removing a page in the
middle can shift the rest of the list.

In release builds the compiler checks every operation except `create` for new memory use.
[`Grow`](../colstore/grow.mli) handles requests for more space.

## How it’s tested

[The tests](../../test/test_lob.ml) try 300 runs of up to 400 operations against a simple
list sorted for each match. After every step, even a refusal, they check how much traded,
each trade, every price and every waiting order. They also try ids that land in the same
slot, reuse pages after many prices trade at once and check memory use for distant prices.

Run `scripts/build.sh @test/lob @test/lob/js/js` to include the
[32-bit Node tests](../../test/lob/js/lob_js.ml).

## Speed

Run `scripts/bench.sh lob_bench 4000000`. The [test](../../bench/lob_bench.ml) starts
empty and follows a slowly moving price, then starts fresh with the same orders spaced
4,096 ticks apart. About 60% of operations are limit orders, 25% cancellations,
10% changes and 5% market orders. The second half starts with 169,253 waiting orders.

One run each on an Apple M4 Pro, before (Dense) and after (Paged) the change to pages.
The rows marked Now show the middle of five runs of today’s version, which keeps
everything about an order side by side in memory.
Times are nanoseconds per operation. The last three times show the middle, the 99th
percentile and the worst average across groups of 1,000 operations.

| Prices | Version | First 2 million | Next 2 million | Millions/s, second half | Middle / 99% / worst, second half | Minor words per operation, first / second |
|---|---|---:|---:|---:|---:|---:|
| Drifting mid | Dense | 145 | 51 | 19.5 | 49 / 75 / 80 | 0.0020 / 0.0020 |
| Drifting mid | Paged | 49 | 43 | 23.3 | 42 / 58 / 71 | 0.0036 / 0.0021 |
| Drifting mid | Now | 42 | 42 | 23.9 | 42 / 54 / 70 | 0.0036 / 0.0021 |
| Sparse | Dense | 1,780 | 236 | 4.2 | 179 / 1,494 / 4,432 | 0.0020 / 0.0020 |
| Sparse | Paged | 64 | 58 | 17.2 | 57 / 76 / 161 | 0.0050 / 0.0020 |
| Sparse | Now | 46 | 47 | 21.4 | 47 / 61 / 131 | 0.0050 / 0.0020 |

The last column counts new memory in OCaml’s space for small objects. The clock alone
uses about 0.002 words per operation. `Gc.minor_words` misses large arrays, so a separate
test uses `Gc.allocated_bytes` to count everything. It requires less than 64 KiB after
creation for four orders spanning the full price range, then less than 4 KiB for 10,000
rounds of cancelling and replacing orders on both sides.
