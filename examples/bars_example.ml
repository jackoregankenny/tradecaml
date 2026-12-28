(* The small parts underneath the charts: numbers, bars, averages and pixels. *)

open Tradecaml

(* colstore: a long list of points that keeps growing. *)
let () =
  let prices = Series.create () in
  for second = 0 to 999_999 do
    Series.append prices (Float.of_int second) (100. +. Float.sin (Float.of_int second /. 1000.))
  done;
  let range = Series.range () in
  Series.minmax prices 400_000 500_000 range;
  assert (range.lo < 99.001 && range.hi > 100.999)

(* market: trades go into one-minute bars, and those into five-minute ones. *)
let () =
  let bars = Bars.create () in
  Bars.append bars ~time:0. ~open_:10. ~high:10. ~low:10. ~close:10. ~volume:1.;
  Bars.tick bars ~price:12. ~volume:3.;
  Bars.tick bars ~price:11. ~volume:2.;
  assert (Bars.high bars 0 = 12. && Bars.close bars 0 = 11. && Bars.volume bars 0 = 6.);
  Bars.append bars ~time:60. ~open_:11. ~high:15. ~low:9. ~close:14. ~volume:4.;
  let five = Interval.resample (Minutes 5) bars in
  assert (Bars.length five = 1 && Bars.high five 0 = 15. && Bars.volume five 0 = 10.)

(* ta: the average of the last three closes. When a price changes, start from
   the bar that changed instead of the beginning. *)
let () =
  let closes = Column.create () and average = Column.create () in
  Column.reserve closes 5;
  Column.reserve average 5;
  List.iteri (Column.set closes) [ 1.; 2.; 3.; 4.; 5. ];
  Kernel.sma ~src:closes ~dst:average ~first:0 ~p:3 ~from:0 ~n:5;
  assert (Column.get average 4 = 4.);
  Column.set closes 4 8.;
  Kernel.sma ~src:closes ~dst:average ~first:0 ~p:3 ~from:4 ~n:5;
  assert (Column.get average 4 = 5.)

(* downsample: a million points on a screen 800 pixels wide. *)
let () =
  let points = Series.create () in
  for i = 0 to 999_999 do
    Series.append points (Float.of_int i) (Float.of_int (i mod 1000))
  done;
  let view = { View.x0 = 0.; x1 = 999_999.; y0 = 0.; y1 = 1000. } in
  let screen = { View.left = 0.; top = 0.; width = 800.; height = 400. } in
  let line = Lod.out () in
  Lod.compute points view screen line;
  assert (Lod.visible line = 1_000_000 && Lod.length line < 3_300)

(* scale: labels for an axis, and numbers as text. *)
let () =
  let ticks = Ticks.numeric ~lo:97. ~hi:103. ~count:4 in
  assert (ticks.values = [| 98.; 100.; 102. |]);
  assert (Text.number ~decimals:2 1234567.891 = "1,234,567.89");
  assert (Text.compact 1_234_567. = "1.23M")

(* engine: a chart's sums without a chart. Fit everything in 800 by 400, then
   ask where a price would be drawn. *)
let () =
  let model = Model.create_data (Bars (Gen.bars 500)) in
  let plot = Model.plot model in
  plot.width <- 800.;
  plot.height <- 400.;
  Model.fit model;
  Model.update model;
  let first, last = Model.visible model in
  assert (first = 0 && last = 500);
  let y = View.py (Model.view model) plot (Model.last_value model) in
  assert (y > 0. && y < 400.)
