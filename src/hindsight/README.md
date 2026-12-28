[← everything in tradecaml](../../README.md#libraries)

# `hindsight`: try an order in a past market

Record the day once. Pick a time and price to see when your order would have traded
and how much you’d have bought or sold. You can look back even as new orders arrive.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.hindsight` to
`libraries` in your `dune` file.

Open `Hindsight` (also available as `Tradecaml.Hindsight`). In
[this example](../../examples/hindsight_example.ml), a buy at 100 gets five lots
(units of the order) if it joins the queue early enough. The same order placed later
gets none. The example calls this imaginary order a ghost.

```ocaml
let h = create () in
let at = begin_event h in
rested h ~side:Sell ~price:103 ~lots:20;
resized h ~side:Sell ~price:103 ~by:20;
touch h ~bid:min_int ~ask:103;
let born = begin_event h in
rested h ~side:Buy ~price:100 ~lots:12;
resized h ~side:Buy ~price:100 ~by:12;
touch h ~bid:100 ~ask:103;
assert (fill h ~at ~side:Buy ~price:100 = never);
let trade = begin_event h in
executed h ~side:Buy ~price:100 ~born ~lots:5;
resized h ~side:Buy ~price:100 ~by:(-5);
touch h ~bid:100 ~ask:103;
(* The buy at 100 traded partially. An earlier ghost was ahead of
   it, a later one behind. A better bid would have traded too. *)
assert (fill h ~at ~side:Buy ~price:100 = trade);
assert (fill_lots h ~at ~event:trade ~side:Buy ~price:100 = 5);
assert (fill_after h ~at ~after:trade ~side:Buy ~price:100 = never);
assert (size h ~at:born ~side:Buy ~price:100 = 12);
assert (size h ~at:trade ~side:Buy ~price:100 = 7);
assert (fill h ~at:born ~side:Buy ~price:100 = never);
assert (fill h ~at:born ~side:Buy ~price:101 = trade);
assert (fill h ~at ~side:Buy ~price:103 = marketable);
let dst = Array.make 6 0 in
raster h ~side:Buy ~ats:[| at; born; trade |] ~low:100 ~height:2 ~dst;
assert (dst = [| trade; never; never; trade; trade; never |])
```

| Name | What it does |
|---|---|
| [`Hindsight`](hindsight.mli) | Records orders and trades, looks up past prices and follows an order from any completed event |

## Record each change

Keep the times yourself. For each waiting order id, also keep its birth event, when it
got its place in the queue. Prices count ticks, the smallest steps a price can move.
Use whole numbers strictly between `min_int` and `max_int`.

| Call | When to use it |
|---|---|
| `begin_event` | Anywhere you could place an order, even if the time repeats. Events start at zero |
| `rested` | An order joins the queue. Include any leftover amount and give a replacement a new birth if it loses its place |
| `executed` | A waiting order trades. Give its side, price, birth and amount traded. A partial trade keeps the birth |
| `resized` | The amount shown changes. Subtract trades at the displayed price. A cancellation or a reduction that keeps its place needs only this call |
| `touch` | End every event with the best buy price (bid) and sell price (ask), even if unchanged. Use `min_int` for no bid and `max_int` for no ask |

Usually you need to report **both** what traded or joined and how much the displayed
amount changed. Ask for results between events. See [how to record a `Lob`](../../test/test_hindsight.ml).

## Follow a buy order

A fill is a trade on your order. `fill` tells you the first event when that would happen.
For a sale, reverse the sides and price comparisons below.

- If someone was already selling at your price or less, you get `marketable`. To work
  out how much was available immediately, start at `best` on the sell side. Walk with
  `next` up to your limit, taking at most `size` at each price.
- At your price, you join the back. A trade with a buyer who joined after you would
  have reached you first. Trades with earlier buyers don’t count.
- You would also have traded if a waiting buyer traded at a lower price, a sell order
  joined the book at or below your bid, or an auction finished below your bid.

The first of those later events wins. `never` means nothing has reached you **so far**.
Use `fill_lots` to count how much reached you in that event. Take at most what you had
left. Then call `fill_after` with the original placement and the event you just found.

For many times and prices use `raster` with your own output array.
[`Ui.Fill_map`](../ui/README.md) draws on those results for a map and a table by distance
from the best price. [The demo](../../demo/hindsight.ml) draws them live.

## Limits

**The market must match the best price first and the oldest order at that price first.**
Your order changes nothing in the recording. Every lot you take remains available to
the original traders. Real traders might react, especially to a large order.

You can’t see hidden orders or work out queue positions from totals alone. If part of
an incoming order neither trades nor waits, you can’t tell how far it could have traded.

An auction matches orders at one price. Call `crossed` with that price. Every strictly
better order trades in full. At the auction price report each waiting order’s trades.
Use `allotted` for late reports that affect only that queue. There’s no sharing in
proportion to size and your order can’t change the auction price.

During a trading halt, report changes to the displayed amounts with `resized` and end each
event with no bid or ask. Don’t call `rested` for orders that join during the halt. When
trading resumes, call `rested` once for each price and side that still shows an amount.

## On real orders

Nasdaq recorded 229,461 trades at the displayed order price across AAPL, AMD, INTC,
MSFT, SPY and TSLA on 30 December 2019. Going by order number, none jumped ahead
of an earlier order at that price.

We tried 120,000 random orders in those stocks and 240,000 more in 12 stocks with halts.
We checked the first trade, then followed orders with 1 to 500 lots left. Every event
and amount matched a separate replay using the same rules. Both sides of the book also
matched at 128 random events per stock. See [how Nasdaq orders get their place](../itch/README.md#following-a-stock),
what the file leaves unknown and [how to repeat the checks](../itch/README.md#tests-and-measurement).

## Tests and speed

[The tests](../../test/test_hindsight.ml) send orders for 1, 8 and `max_int` lots through
a matching engine. After every step they compare results, including the book and the
grid of first trades.

| To check | Run |
|---|---|
| Native code | `JOBS=2 scripts/build.sh @test/hindsight` |
| 32-bit results | `JOBS=2 scripts/build.sh @test/hindsight/js` |
| Recording, single orders and a 1200 by 200 grid over a million events | `JOBS=2 scripts/bench.sh hindsight_bench` |

It remembers changes at each price and how far trades reached, so it can skip whole
stretches of the day. Counting lots reads just that event’s reports. A new price can
move the other prices on that side. Space follows the number of reports and changes
to sizes and best prices, however wide the gaps between prices.
