[← everything in tradecaml](../../README.md#libraries)

# `ui`: work out what to draw on a trading screen

Make a price ladder showing how much is waiting to buy and sell, or a map of where an
order would have traded. You handle drawing, keys, clicks and sending orders. It works
in a terminal or browser.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.ui` to
`libraries` in your `dune` file.

In [this example](../../examples/ladder_example.ml) each row covers two ticks, the smallest
steps a price can move. The bid (best buy price) and ask (best sell price) share a row.

```ocaml
open Md
open Micro
open Ui

let () =
  let book = Depth.create () and traded = At_price.create () in
  Depth.set book ~side:Bid ~price:100 ~size:5;
  Depth.set book ~side:Ask ~price:101 ~size:3;
  let t = Ladder.create ~rows:5 ~group:2 ~traded book in
  Ladder.set_own t ~side:Bid ~price:100 ~size:2;
  At_price.add traded ~side:Buy ~price:101 ~size:4;
  Ladder.sync t;
  assert (Ladder.price t 2 = 100 && Ladder.row_of t 101 = 2);
  assert (Ladder.bid t 2 = 5 && Ladder.ask t 2 = 3);
  assert (Ladder.own_bid t 2 = 2 && Ladder.bought t 2 = 4);
  let v = Ladder.version_of t 2 in
  Depth.set book ~side:Bid ~price:99 ~size:1;
  Ladder.sync t;
  assert (Ladder.bid_cum t 3 = 6 && Ladder.version_of t 2 = v)
```

| Name | What it does |
|---|---|
| [`Ladder`](ladder.mli) | Combines [waiting orders](../md/depth.mli), your own orders and optional [trades by price](../micro/at_price.mli) in a fixed number of rows |
| [`Grid`](grid.mli) | Gives tables and ladders the same edges for drawing and picking cells |
| [`Fill_map`](fill_map.mli) | Shows when an order would first trade and how far the price moved afterwards |

## Draw a ladder

Apply new prices and user input, then call `sync` once. Start at row 0, the highest
prices, and finish at `rows t - 1`. Each label gives the lowest price in that row.
With four ticks per row, −1 goes in the row labelled −4. Use `row_of` to place a mark.
A click gives you a range. Your app chooses the exact order price.

Set your own waiting amount separately for each side and price. Give the full amount,
not the change. All amounts stop at `max_int`. The ladder doesn’t guess when your orders
trade or who started an unknown trade. You supply any last-trade display and order controls.

| Setting | What happens |
|---|---|
| Start | Centres halfway between the best prices, rounded down, even if the buy price exceeds the sell price. With one side it uses that price, with neither it uses zero |
| `Manual` | The starting mode. Prices stay put on screen |
| `Follow { margin = 3 }` | Recentres if either best price reaches the outer three rows or jumps off screen. An empty book stays still. If the gap is too wide, the middle wins |
| Scroll | Goes back to `Manual` |
| `recentre` | Centres once without changing mode |

Remember `version_of` for each row. Draw new rows and those whose version changed.
If bars use `max_size`, redraw them when it changes too. `Grid` rounds each edge from
the start so rounding errors don’t add up. Keep one stamp per visible cell with its
entry, version and highlights. You handle changes to the whole grid.

`sync` checks the visible rows that changed. Running totals start at the best price,
even off screen, so it also checks the gap to the screen. It stops carrying a change
along once totals agree again. A new layout, a reset or too many changes to remember
can mean checking every row.

## See where an order would have traded

Start with an empty [`Hindsight` history](../hindsight/README.md). After each `touch`,
call `Fill_map.append` with the time and both best prices. Each column uses the middle
of a time interval. Each row covers one tick, lowest first. At or below the middle of
the two prices the map tries a buy. Above it, it tries a sale.

In [this example](../../examples/fill_map_example.ml) a buy at 100 trades at second 4.
Ten seconds later the middle price is 101.5, a gain of three half ticks. If you wait only
two seconds, only orders placed in the second half of those four seconds qualify.

```ocaml
open Ui

let () =
  let h = Hindsight.create () in
  let m = Fill_map.create ~horizon:10. h in
  let close time bid ask =
    Hindsight.touch h ~bid ~ask;
    Fill_map.append m ~time ~bid ~ask
  in
  let rest side price =
    Hindsight.rested h ~side ~price ~lots:1;
    Hindsight.resized h ~side ~price ~by:1
  in
  let trade side price born =
    Hindsight.executed h ~side ~price ~born ~lots:1;
    Hindsight.resized h ~side ~price ~by:(-1)
  in
  let bid = Hindsight.begin_event h in
  rest Buy 99;
  rest Buy 100;
  rest Sell 101;
  rest Sell 102;
  close 0. 100 101;
  let ask = Hindsight.begin_event h in
  trade Buy 100 bid;
  rest Sell 100;
  close 4. 99 100;
  let dst = [| 0 |] in
  let draw () =
    Fill_map.raster m ~mode:Outcome ~start:0. ~stop:2. ~low:100 ~columns:1 ~rows:1 ~dst
  in
  draw ();
  assert (dst.(0) = Fill_map.pending);
  ignore (Hindsight.begin_event h);
  trade Sell 100 ask;
  trade Sell 101 bid;
  rest Buy 101;
  close 14. 101 102;
  draw ();
  assert (dst.(0) = 3);
  let buys = [| Fill_map.stats () |] in
  Fill_map.by_distance m ~start:0. ~stop:4. ~patience:2. ~side:Buy ~dst:buys;
  assert (Fill_map.share buys.(0) = 0.5);
  assert (Fill_map.mean_wait buys.(0) = 1.);
  assert (Fill_map.mean_markout buys.(0) = 1.5)
```

| Call | What you get |
|---|---|
| `probe` | One order’s result |
| `raster` | A grid of waits or price moves after the first trade |
| `by_distance` | A table by distance from the best price, weighted by how long you could have placed each order |

The map looks up the middle price a chosen time after each trade. Another update at
the latest time can still change it. Changing that delay means one pass over each column.

Quiet stretches count in full. Repeated times add no weight. Recent orders may still
be waiting. If the later price isn’t known, only the average price move leaves that
trade out. **These moves aren’t real profit.** They ignore order size, fees and how the
market might react.

## Tests and speed

[Grid tests](../../test/ui/test_grid.ml) check clicks against a scan, stamps against the
last input and shortened UTF-8 text against every possible prefix.
[Map tests](../../test/ui/test_fill_map.ml) check each step of repeatable simulated days
against individual orders and sums worked out event by event.

Run `JOBS=2 scripts/build.sh @test/ui/fill_map @test/ui/js` for native and 32-bit checks.
`JOBS=2 scripts/bench.sh fill_map_bench` times loading the demo, both 1400 × 200 maps
and both sides of the distance table on a million events.

One run of `scripts/bench.sh ui_bench` on an Apple M4 Pro timed 100,000 frames per case
after warm-up. It used 60 rows, four changes to waiting amounts per trade on average,
prices made up before timing and one `sync` per frame. Each frame used 0.00010 words of
memory including the counters. The machine’s load averages ended at 3.52, 3.39 and 3.35.
Times are nanoseconds per frame.

| Changes per frame | 1 tick per row (ns/frame) | 10 ticks per row (ns/frame) |
|---:|---:|---:|
| 1 | 125.2 | 77.4 |
| 5 | 640.8 | 1,334.1 |
| 10 | 728.8 | 2,503.8 |
| 50 | 1,403.5 | 4,500.1 |
| 100 | 1,646.1 | 5,039.5 |
| 200 | 2,255.9 | 5,793.1 |
