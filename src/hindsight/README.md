# Hindsight

When would a tiny bid placed behind the queue at 100 have traded?
Change the tick, side or placement event and ask again. Record a day
once, query after each event, or draw a grid of first fills.

Link `tradecaml.hindsight` and open `Hindsight`, also available as
`Tradecaml.Hindsight`. From [the example](../../examples/hindsight_example.ml):

```ocaml
let h = create () in
let at = begin_event h in
rested h ~side:Sell ~price:103;
touch h ~bid:min_int ~ask:103;
let born = begin_event h in
rested h ~side:Buy ~price:100;
touch h ~bid:100 ~ask:103;
assert (fill h ~at ~side:Buy ~price:100 = never);
let trade = begin_event h in
executed h ~side:Buy ~price:100 ~born;
touch h ~bid:100 ~ask:103;
(* The buy at 100 traded partially. An earlier ghost was ahead of
   it, a later one behind. A better bid would have traded too. *)
assert (fill h ~at ~side:Buy ~price:100 = trade);
assert (fill h ~at:born ~side:Buy ~price:100 = never);
assert (fill h ~at:born ~side:Buy ~price:101 = trade);
assert (fill h ~at ~side:Buy ~price:103 = marketable);
let dst = Array.make 6 0 in
raster h ~side:Buy ~ats:[| at; born; trade |] ~low:100 ~height:2 ~dst;
assert (dst = [| trade; never; never; trade; trade; never |])
```

## Recording

Keep event times and a map from resting order id to birth event in the
caller. Start an event for each possible placement boundary, even when
the clock repeats. Report each execution with the maker's side, price
and birth. A partial fill leaves the birth unchanged. A replacement
losing priority gets a fresh birth if it rests. Report new rests,
including remainders. Cancellations and priority-preserving reductions
need no separate report. Close with the resulting best bid and ask,
even when unchanged. Query between events. See the [interface](hindsight.mli)
for limits and the [Lob adapter in the tests](../../test/test_hindsight.ml)
for a working producer.

## Why one pass works

Until the ghost first trades the real book evolves exactly as recorded.
Consider a buy just after event t. Sells work in reverse.

* If the ask was at or below its tick, the buy was immediately
  `marketable`. Store changes in the opposite best and look up the last
  change at or before t.
* At the same tick, an execution of a maker born at b proves that every
  still-waiting ghost with t < b would have traded. An older maker can
  trade without reaching the ghost. Keep just record-high births and
  their execution events, taking the largest birth within one event.
  A discarded birth could only release ghosts already released. The
  first retained birth strictly greater than t gives the queue answer.
* A seller trading lower, resting at or below the bid, or clearing an
  auction lower would also have met the ghost. Keep the furthest reach
  per event, shifting a rest one tick to include equality. A binary
  tree of minima skips entire intervals that failed to reach the bid.
  Compute each minimum once when both children are complete.

The earlier of queue and reach wins. With neither, return `never` so
far. Recording is amortised O(1) per report and a point query costs
O(log N) for N events, assuming constant-time price probes. Space follows
retained executions, reaches and quote changes, independent of price gaps.

The raster walks columns backwards. Between adjacent columns it searches
for the first reach of the most competitive price, assigns the same event
to all prices it crossed, then resumes at the next reach for the remaining
prices. Unreached rows inherit the answer to their right. A backwards
walk over each row's queue breakpoints and a final check of each column's
touch complete the grid. The caller's buffer holds the running answers.

## On real orders

The rules above rest on price-time priority. On Nasdaq's own record of
30 December 2019, AAPL, AMD, INTC, MSFT, SPY and TSLA had 229,461 trades at the
price their order showed. None passed an order at that price that was entered
earlier, going by order number. For 120,000 ghosts placed at random through the
day, `fill` gave the same answer as following each one message by message, by
the same rules but with no index. [`Itch.Stock`](../itch/README.md#following-a-stock)
does the ranking, says what the feed leaves unknown and has the commands to
repeat this.

[`Ui.Fill_map`](../ui/README.md) turns a record into a picture and a table by
distance from the touch, and [the demo](../../demo/hindsight.ml) draws it live.

## Limits

This models the first trade of one vanishingly small order that never
cancels. It assumes price-time priority and no market reaction. It cannot
estimate how much would fill, recover hidden liquidity or infer priority
from aggregate depth. A discarded aggressive remainder that neither
prints nor rests leaves no evidence of how far it could have traded.
Auction prints give strict trade-through only. Supply maker executions
for queue priority at the clearing tick, with `allotted` if they arrive
after the print. No pro-rata allocation or
change in the clearing price is modelled.

[Tests](../../test/test_hindsight.ml) replay a real one-unit ghost against
million-unit lots and compare every prefix, including the grid.
Run `JOBS=2 scripts/build.sh @test/hindsight` for the native checks,
`JOBS=2 scripts/build.sh @test/hindsight/js` for 32-bit checks and
`JOBS=2 scripts/bench.sh hindsight_bench` for recording, point queries
and a 1200 by 200 raster over a million events.
