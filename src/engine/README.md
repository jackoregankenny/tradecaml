[← everything in tradecaml](../../README.md#libraries)

# `engine`: a chart, without the drawing

Everything a chart has to work out before it can draw: what is on screen, how tall it should
be, where each candle goes, what is under the mouse. It knows nothing about browsers, so you
can draw the answer anywhere.

If you want a chart on a web page, you want [`tradecaml-web`](../web/README.md), which does
the drawing too.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.engine` to
`libraries` in your `dune` file.

From [an example you can run](../../examples/bars_example.ml):

```ocaml
let model = Model.create_data (Bars (Gen.bars 500)) in
let plot = Model.plot model in
plot.width <- 800.;
plot.height <- 400.;
Model.fit model;
Model.update model;
let first, last = Model.visible model in
assert (first = 0 && last = 500)
```

| Name | What it works out |
|---|---|
| [`Model`](model.mli) | What is on screen. Dragging, zooming, fitting the height, following live prices |
| [`Candles`](candles.mli) | Where each candle and volume bar goes. Zoomed far out, it joins candles in twos, fours and eights |
| [`Style`](style.mli) | The [kinds of chart](../../docs/chart-types.md) made from price bars |
| [`Bricks`](bricks.mli) | Kinds of chart that ignore time: Renko, line break, Kagi, point and figure |
| [`Histogram`](histogram.mli) | Bars above and below zero, as in MACD |
| [`Profile`](profile.mli) | How much traded at each price, for the bars on screen |
| [`Sessions`](sessions.mli) | The same for each day, and how long the price spent at each level |
| [`Drawing`](drawing.mli) | Trend lines, boxes and Fibonacci levels: where they are, what you clicked, saving them |
| [`Track`](track.mli) | Your own points on the chart, such as your trades, your position or your profit |
| [`Feed`](feed.mli) | Loading older bars as you scroll back, live trades, changing symbol |
| [`Theme`](theme.ml), [`Frame_stats`](frame_stats.mli) | Colours, and how long frames take |

The parts that run for every price or every frame are checked by the compiler never to make
garbage, so there are no pauses to clean it up.
