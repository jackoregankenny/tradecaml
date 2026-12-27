# Hindsight

How many lots would a bid at 100 have bought, and when? What was on
offer three events earlier? Record the day once. Read the book or
follow an order from any closed event, even while the day is running.

Link `tradecaml.hindsight` and open `Hindsight`, also available as
`Tradecaml.Hindsight`. From [the example](../../examples/hindsight_example.ml):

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

## Recording

Keep event times and a map from resting order id to birth event in the
caller. Start an event for each possible placement boundary, even when
the clock repeats. Report each execution with the maker's side, price,
birth and lots traded. A partial fill leaves the birth unchanged. A
replacement losing priority gets a fresh birth if it rests. Report new
rests, including remainders, with their size.

Record each change to the displayed book separately with `resized`.
An execution takes lots away at the price shown. A cancellation or a
reduction that keeps priority needs only that change. Close with the
resulting best bid and ask, even when unchanged. Query between events.
See the [interface](hindsight.mli) and the [Lob adapter](../../test/test_hindsight.ml).

## Why one pass works

The hypothetical order, or ghost, takes volume without using it up.
The real book follows the same path however much the ghost trades.
Consider a buy just after event t. Sells work in reverse.

* If the ask was at or below its tick, the buy was immediately
  `marketable`. To take what was there, start at `best` on the sell
  side and walk with `next` up to the limit, taking at most `size` at
  each tick. The best prices have their own history. Each displayed
  price keeps its final size for each event that changed it. A binary
  search finds the last change at or before t.
* At the same tick, an execution of a maker born at b reaches the ghost
  exactly when t < b. Keep one entry per execution event at that tick,
  with the highest birth seen so far. The first birth above t gives the
  first queue fill. For later fills, also search for the first event
  after the last fill. Take the later of the two positions. If makers
  traded out of order, check the candidate against that event's own
  reports and skip any that fail.
* A seller trading lower, resting at or below the bid, or clearing an
  auction lower would also have met the ghost. Keep the furthest reach
  per event, shifting a rest one tick to include equality. A binary
  tree of minima skips entire intervals that failed to reach the bid.
  Compute each minimum once when both children are complete.

The earlier of queue and reach wins. With neither, return `never` so
far. For the quantity, `fill_lots` adds up just the reports in that
event that reached the ghost. Cap that at the lots left, then use
`fill_after` with the original placement and the event just found.
A cross through the limit can fill any remaining size.

With price-time priority and constant-time price probes, finding a fill
costs O(log N) for N events. Counting lots adds a scan of one event's
reports. Recording a report costs amortised O(1). Updating a displayed
size takes O(log P) for P prices ever shown on that side, plus O(P) to
insert a new price. Space follows reports, size changes and quote changes,
independent of gaps between prices.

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
earlier, going by order number.

For 120,000 random placements in those stocks and 240,000 more in 12
stocks with halts, we compared first fills and followed orders with
one to 500 lots left through later messages. Every event and quantity
agreed with a separate replay using the same rules. Both sides of the
book also matched at 128 random events per stock. [`Itch.Stock`](../itch/README.md#following-a-stock)
does the ranking, says what the feed leaves unknown and has the commands
to repeat this.

[`Ui.Fill_map`](../ui/README.md) turns a record into a picture and a table by
distance from the touch, and [the demo](../../demo/hindsight.ml) draws it live.

## Limits

This assumes price-time priority and no market reaction. A large
order could change later trades in a real market. The model leaves
every recorded lot available to the original participants. It cannot
recover hidden liquidity or infer priority from aggregate depth. A
discarded aggressive remainder that neither prints nor rests leaves
no evidence of how far it could have traded.

An auction print fills every strictly better order. Supply maker
executions for priority at the clearing tick, with `allotted` for late
reports that only affect that queue. There is no pro-rata allocation
or change to the clearing price. During a halt, record displayed sizes
as usual and close with an empty touch. Report all available levels
as rests when matching resumes.

[Tests](../../test/test_hindsight.ml) replay orders of one, eight and
`max_int` lots through a matching engine and compare every prefix,
including the book and first-fill grid.
Run `JOBS=2 scripts/build.sh @test/hindsight` for the native checks,
`JOBS=2 scripts/build.sh @test/hindsight/js` for 32-bit checks and
`JOBS=2 scripts/bench.sh hindsight_bench` for recording, point queries
and a 1200 by 200 raster over a million events.
