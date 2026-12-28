[← everything in tradecaml](../../README.md#libraries)

# `tradecaml-web`: charts, ladders, tables and a command bar

Fast pieces for a trading screen in the browser. Each one fills a box on your page. You
give it data, and tell it when the data changes.

- [A chart](#a-chart)
- [A price ladder](#a-price-ladder)
- [A live table](#a-live-table)
- [A command bar](#a-command-bar)
- [A tiny line chart](#a-tiny-line-chart)
- [Linked charts of your trades](#linked-charts-of-your-trades)
- [A map of past orders](#a-map-of-past-orders)
- [Make your own](#make-your-own)

## Add it to your project

1. [Install tradecaml](../../docs/building.md#install).
2. Name it in your `dune` file:

   ```lisp
   (executable
    (name page)
    (modes js)
    (libraries tradecaml tradecaml-web))
   ```

3. Put a box for each piece on your page, and give the box a size:

   ```html
   <div id="chart" style="height: 500px"></div>
   <script src="page.bc.js"></script>
   ```

4. Start your code with these lines. `place` finds a box by its name.

   ```ocaml
   open Tradecaml
   open Tradecaml_web

   let place id = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |]
   ```

The code below comes from [one small page](../../examples/page/page.ml) with everything
on it. To see it, run `scripts/build.sh @demo` and open
`_build/default/examples/page/page.html`. For a bigger one, see
[the trading terminal](../../demo/terminal.ml).

## A chart

```ocaml
let bars = Gen.bars 5_000
let chart = Chart.create_candles ~parent:(place "chart") ~name:"TEST" bars
let average = Chart.add_indicator chart (Sma 20)
let trade price = Chart.tick chart ~price ~volume:5.
```

`Gen.bars` makes up prices to try things with. For your own, use `Bars.of_arrays`. Call
`Chart.tick` for each new trade and `Chart.append_bar` to start the next candle.

- [Kinds of chart](../../docs/chart-types.md), with pictures
- [Indicators, drawing tools, live data and your own trades on the chart](../../docs/api.md)
- [Every function](chart.mli)

It draws with the graphics card (WebGPU) if the browser can, and with ordinary canvas if
not. When nothing changes, it does nothing.

## A price ladder

Every price in a column, with the buyers on the left and the sellers on the right.

```ocaml
let book = Depth.create ()
let ladder = Ladder.create book
let ladder_view = Ladder_view.create ~parent:(place "ladder") ladder

let quote side price size =
  Depth.set book ~side ~price ~size;
  Ladder_view.changed ladder_view
```

Prices are whole numbers of ticks. A tick is the smallest step the price can move. You can
also show your own orders and how much has traded at each price.

| To do this | Do this |
|---|---|
| Move up or down | Scroll |
| Go back to the current price | Double-click a price, or press Home |
| Pick a price | Click it, or use the arrow keys and Enter |

Picking a price calls your `on_click` function. It never sends an order by itself.
[Every function](ladder_view.mli).

## A live table

For watchlists, orders and trades. It only draws the rows you can see, so 100,000 of them
are fine. First say what the columns are, then add rows:

```ocaml
open Table

let rows = Source.log ~nums:2 ~texts:1 ()

let table =
  Datatable.create
    Schema.[| column ~width:10 "Symbol" Text (Str 0);
              column ~width:10 "Last" (Number { decimals = 2 }) (Num 0);
              column ~width:10 "Change" (Change { decimals = 2 }) (Num 1) |]
    rows

let table_view = Table_view.create ~parent:(place "table") ~flash:true table

let last_price row price =
  Datatable.set_num table ~row ~col:1 (Float_u.of_float price);
  Table_view.changed table_view
```

`Num 0` is the first number in each row and `Str 0` is the first piece of text.
`~flash:true` lights up a cell when it changes.

| To do this | Do this |
|---|---|
| Sort | Click a heading. Shift-click another to sort by both |
| Resize a column | Drag the line beside its heading |
| Move a column | Drag its heading |
| Pick a row | Click it, or use the arrow keys |
| Open or close a group | Click it, or press Enter |
| Use the headings from the keyboard | Left and Right to move, Enter to sort, Alt with an arrow to resize, Alt and Shift with an arrow to move the column |

Set `~follow:true` to stay at the newest row, as a list of trades should. Scrolling stops
it, and `Table_view.set_follow` starts it again. [Every function](table_view.mli), and
[filters, groups and totals](../table/README.md).

## A command bar

Press Cmd-K or Ctrl-K, type part of a name, press Enter.

```ocaml
let commands = Command.create ()

let () =
  Command.register commands
    (Command.make "fit" ~title:"Show every bar" (fun _ -> Chart.fit chart))

let palette = Palette_view.create ~parent:(Jsx.get Jsx.document "body") commands
```

Commands can take words after them, such as a symbol, and Tab finishes the word for you.
Make one command bar for the whole page. It shows your keyboard shortcuts but doesn’t
listen for them. [The terminal](../../demo/terminal.ml) shows how to do that.
[Every function](palette_view.mli), and [more on commands and shortcuts](../keys/README.md).

## A tiny line chart

```ocaml
let line = Spark.create ~parent:(place "spark") series in
Series.append series x y;
Spark.changed line
```

A line and a dot on the last value, with nothing else. `Spark.draw` puts the same thing in
a table cell. [Every function](spark.mli).

## Linked charts of your trades

Where does a strategy lose money? Give each trade a place in several charts, such as its
time of day and how long it waited. Drag across one chart, and all the others show only
those trades.

```ocaml
let view = Slice_view.create charts in
Slice_view.mount view ~parent:(place "time") ~title:"Time of day" ~chart:0 hours;
Slice_view.mount view ~parent:(place "wait") ~title:"Seconds waited" ~chart:1 waits;
Slice_view.set_on_select view (fun () -> show (Slice.Charts.kept charts))
```

Each chart goes in its own box, so you decide the layout. The bars show the average result.
The grey strip under them shows how many trades that is based on. The thin lines show how
sure we are of each average. A pale bar could easily be zero.

| To do this | Do this |
|---|---|
| Pick a range | Drag across it |
| Change it | Drag an edge, or drag the middle to move it |
| Pick one bar | Click it |
| Let go | Double-click, or press Escape |
| Use the keyboard | Left and Right to look, Shift with them to pick a range, Enter to pick one bar |

Call `Slice_view.changed` after you add trades. [Try it](https://jackoregankenny.github.io/tradecaml/slice.html),
read [the demo](../../demo/slice.ml), or see [every function](slice_view.mli) and
[how to add the trades, and tell whether it is just luck](../slice/README.md).

## Profit over time

How much did you make, and how bad did it get along the way? Give the view a box with
a width and a height. Name the parts if you want to see where the money came from.

```ocaml
let mount ~theme ~parent =
  let curve = Tradecaml.Profit.Curve.create ~parts:4 in
  let names = [| "At the trade"; "First 5 seconds"; "Holding"; "Fees" |] in
  let view = Profit_view.create ~theme ~names ~parent curve in
  curve, view
```

Record the running totals in the curve and call `Profit_view.changed view` after each
batch. The line shows the high and low in each pixel, so even a brief plunge shows up.
Rows sit equally far apart. The clock still counts nights and weekends.

Drag across the line. The figures and bars now cover just that stretch, starting at
its first row. The shading shows how far you were below a high. The dots mark the
worst fall. “Back in” counts from that high until you reached it again. A smaller
fall may have taken longer to make up.

| To do this | Do this |
|---|---|
| Change the stretch | Drag either edge, or the middle to move it |
| Go back to measuring everything in view | Click or press Escape |
| Inspect a row | Point at it, or use Left and Right. Hold Shift to select |
| Zoom | Scroll, pinch, or press + and − |
| Move through time | Scroll sideways, or press Home or End to jump |

The view follows new rows until you move back. A selection stays on the rows you picked.
[Try it](https://jackoregankenny.github.io/tradecaml/profit.html), read
[the demo](../../demo/profit.ml), or see [every function](profit_view.mli).

## Is it still working?

Your strategy earned a tick a day in the backtest. Now it’s had a bad week.
How much has changed? Give the view a box with a width and a height.

```ocaml
let mount ~theme ~parent backtest =
  let history = Tradecaml.Still.create backtest in
  let view = Still_view.create ~theme ~parent history in
  fun profit ->
    Tradecaml.Still.add history profit;
    Still_view.changed view
```

Add each day’s profit. The thin line shows how much more or less you’ve earned
per day than in the backtest. The band shows how big the gap could be, assuming
it was the same from day one. A single big loss can pull the line down with
hardly a dent in the band. Now and then no single gap fits, and the band stops.
“Backtest profit gone” marks a drop equal to the average profit in the backtest.
The band alone can’t tell you whether the strategy makes money.

The steps below only climb, because they remember the strongest sign of a change so
far. If nothing changes, the chance of ever reaching the 1 in 20 line is at most
1 in 20. [Here’s what that rests on](../still/README.md#good-to-know). The dot marks
the first alarm. The vertical line is a guess at when the change began. It can be
weeks out.

Point at a day or use Left and Right to see what you knew then. Home and End
jump to the first and last results. Escape clears the reading. Use a longer
period, such as a week, if one day tells you about the next.

[Try it](https://jackoregankenny.github.io/tradecaml/still.html), read
[the demo](../../demo/still.ml), or see [every function](still_view.mli) and
[what the numbers mean](../still/README.md).

## A map of past orders

Time runs left to right and price runs up. Every point is an order you could have placed
there and then. Green means that a while after it traded, the price had moved its way.
Red means it hadn’t. Blank means it never traded.

```ocaml
let view = Hindsight_view.create ~parent:(place "map") map in
Ui.Fill_map.set_horizon map 60.;     (* look a minute past each trade *)
Hindsight_view.changed view
```

| To do this | Do this |
|---|---|
| Zoom in and out of time | Scroll, or press + and − |
| Move about | Drag, or use the arrow keys |
| See one order’s life | Point at it. Click to keep it there, Escape to let go |
| Go back to the last 30 minutes | Double-click, or press Home |

It leaves out fees, the size of your order, and how others would have reacted to it.
[Try it](https://jackoregankenny.github.io/tradecaml/hindsight.html), read
[the demo](../../demo/hindsight.ml), or see [every function](hindsight_view.mli) and
[where the answers come from](../hindsight/README.md).

## Make your own

The pieces above are built from smaller ones, and you can use those too. Start by copying
[`spark.ml`](spark.ml), the shortest.

| Name | What it does |
|---|---|
| [`Surface`](surface.mli) | Makes the box and its layers, and keeps them the right size and sharp |
| [`Frame`](frame.mli) | Redraws at most once per screen refresh, and only if something changed |
| [`Paint`](paint.mli) | Colours and fonts, in light and dark |
| [`Pointer`](pointer.mli) | Mouse, touch, scrolling and keys |
| [`Pane`](pane.mli) | A strip of a chart with its own scale and labels |
| [`Canvas`](canvas.mli) | Drawing lines, areas and text |
| [`Jsx`](jsx.mli) | Calling JavaScript from OCaml |

Every piece lives the same way:

1. **Create.** Make a `Surface`, a `Frame` and a `Paint`. Tell the surface what to do when
   its size changes.
2. **Lay out.** When the size changes, work out where things go. If `Surface.layout` says
   the screen’s sharpness changed, make a new `Paint`. Then ask for everything to be drawn.
3. **Change.** When something changes, call `Frame.invalidate` and say which layers need
   drawing again. Don’t draw yet.
4. **Draw.** The frame calls you once, just before the screen refreshes. Draw the layers it
   names. Return `true` only if you want to be called again straight away, to animate.
5. **Destroy.** Cancel the frame, free anything on the graphics card, and remove the
   surface.

[Tests](../../test/web/recording.cjs) record what each piece draws, press its keys and check
that it cleans up after itself.
