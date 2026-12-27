# Headless widgets

[Ui.Ladder](ladder.mli) turns an [L2 book](../md/depth.mli), optional
[traded volume](../micro/at_price.mli) and the user's resting orders into
a fixed number of price rows. Link `tradecaml.ui` in a terminal or browser
application. The caller owns drawing, input and order entry.

From [ladder_example.ml](../../examples/ladder_example.ml), where bid
and ask land in the same two-tick row:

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

## Reading a frame

Apply the feed and any input, then call `sync` once. Iterate from row 0
(highest prices) to `rows t - 1`. Each row includes its low tick and
excludes the next multiple of `group`. For example, with four ticks per
row, −1 belongs to the row labelled −4. Use `row_of` to place a mark.
A click on a grouped row identifies an interval. Choosing an exact order
price within it is up to the application.

Keep the previous `version_of` per screen row. Repaint if it differs or
the row is new. If scaling bars by `max_size`, also redraw bars when that
scale changes. Each source has its own change range. A sync revisits only
the affected visible rows, propagating cumulative changes outwards until
the running total agrees again. A layout change, source reset or expired
change log can require a full pass. Cumulative sizes start at the best
price, so scrolling away doesn't change them; while the best price is off
screen, a sync also walks the ticks between it and the window. All lot
columns saturate at `max_int`.

## Keeping prices steady

Creation centres on the midpoint rounded down, the only available best
price, or zero for an empty book. A crossed book uses the same midpoint
and keeps both sides. The initial mode is `Manual`. Set `Follow { margin = 3 }`
to recentre when either best price enters the outer three rows or jumps
off screen. An empty book leaves the window still. If the spread exceeds
the window, the midpoint takes precedence. Scrolling switches back to
`Manual`. Calling `recentre` leaves the mode alone.

Own sizes are absolute at each tick and side. They are displayed separately
from market depth. The model does not infer fills, classify unknown trades,
or supply last-trade or order-entry controls.

## Frame cost

One run of `scripts/bench.sh ui_bench` on an Apple M4 Pro, with load
averages of 3.52, 3.39 and 3.35 at completion. Each case measures 100,000
frames after warmup, with 60 rows, four depth changes per trade on average
and one sync per frame. The price sequence is generated before timing.
Each case measured 0.00010 words per frame including counter overhead.

| Changes per frame | 1 tick per row (ns/frame) | 10 ticks per row (ns/frame) |
|---:|---:|---:|
| 1 | 125.2 | 77.4 |
| 5 | 640.8 | 1,334.1 |
| 10 | 728.8 | 2,503.8 |
| 50 | 1,403.5 | 4,500.1 |
| 100 | 1,646.1 | 5,039.5 |
| 200 | 2,255.9 | 5,793.1 |

## Grid geometry

[Grid](grid.mli) shares the drawing and hit-test boundaries of the ladder
and table. Rounded cumulative edges avoid drift at fractional scales.
Keep one stamp per visible slot and update it with the entry, version and
highlight flags. The caller handles changes that affect the whole grid,
including the ladder bar scale. [Native properties](../../test/ui/test_grid.ml)
compare picking with a linear scan, stamps with the last input, and UTF-8
truncation with enumerating the prefixes.

## First fills by time and price

[Fill_map](fill_map.mli) adds a clock and quotes to a caller's
[Hindsight](../hindsight/README.md) index. Append after each touch.
Each column samples the middle of a time bin, each row a tick, low
prices first. Place a buy at or below mid, a sell above. Two first-fill
rasters supply the answers. Read the mid as of fill time plus horizon
in constant time per cell. A cursor settles each target once as the day
advances, or rebuilds the column in one pass on a horizon change.
At the latest timestamp a tied update can still move the mid.

From [fill_map_example.ml](../../examples/fill_map_example.ml), a buy
at 100 fills at second 4. Ten seconds later the mid is 101.5, so the
map shows +3 half ticks. With two seconds of patience only placements
in the latter half of the first four seconds qualify.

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

Use `probe` for one order or `by_distance` for a time-weighted table.
Within a run of unchanged same-side touch, later orders cannot fill
earlier at a fixed price. Split the run only if the endpoint fills
differ. Intersect each interval with the patience cutoff and integrate
wait over it. A long quiet interval counts in full, repeated timestamps
add no weight. The last placements may still be waiting as the day runs.
Unobserved markouts drop out of the markout mean only. These hypothetical
moves ignore size, fees and market reaction and do not measure real profit.

[Properties](../../test/ui/test_fill_map.ml) check every prefix of seeded
Lob days against individual fill queries and integration per event.
Run `JOBS=2 scripts/build.sh @test/ui/fill_map @test/ui/js` for native and
32-bit checks. `JOBS=2 scripts/bench.sh fill_map_bench` times the demo
preload, both 1400 × 200 maps and both sides of the distance table on
a million events.
