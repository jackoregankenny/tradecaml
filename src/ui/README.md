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
