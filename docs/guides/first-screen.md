[← everything in tradecaml](../../README.md#libraries)

# Build your first trading screen

<!-- code: starter/screen.ml -->

You’ll watch the price of one made-up share, ALP. You’ll see what buyers will
pay and what sellers will take. Then you’ll buy a share, watch your profit
change and sell it again.

![The finished screen: a price line, a ladder of waiting orders with Buy and Sell buttons, and a profit line with what it came from](../img/first-screen.webp)

Everything runs in your browser. All the prices are in cents. No money changes
hands. Reload the page to start again with the same prices and no shares.

## Install tradecaml

Follow [steps 1 and 2 of the install page](../building.md#install). Keep that
terminal open. You should be in the `tradecaml` folder. Run `ls starter` and
look for `screen.ml` and `index.html`.

## Make your own copy

The [starter](../../starter) is the whole screen. Copy it out so you can
change it. Give the copy a new name if you already have a folder called
`my-screen` next to `tradecaml`.

```sh
cp -R starter ../my-screen
cd ../my-screen
dune build
open _build/default/index.html
```

On Linux, use `xdg-open _build/default/index.html` for the last line. Or open
that file in your browser. You don’t need a server.

Dune is the build tool. It reads [dune-project](../../starter/dune-project)
to find the project name and [dune](../../starter/dune) to see which
libraries you need. It turns [screen.ml](../../starter/screen.ml) into
`screen.bc.js`, the JavaScript that the browser runs. The page loads that
file from the same folder.

Click **Buy**. Watch **Position**, the number of shares you hold, go to 1.
Click **Sell** to bring it back to 0.

## Draw the price

Now build the same screen a piece at a time. In `my-screen`, keep the finished
code beside you and start a blank file.

```sh
mv screen.ml screen.ml.save
touch screen.ml
```

Leave [index.html](../../starter/index.html) as it is. It already has a box
called `chart`, a place for the price called `mid` and the two buttons.
Edit the files in `my-screen`. Dune replaces the copies in `_build`.

Put this at the top of `screen.ml`. The two `open` lines let you use short
names like `Chart`. A `let` gives a name to a value or a function. Here
`element` finds a box on the page. `Jsx` lets OCaml call the browser’s
JavaScript functions.

```ocaml
open Tradecaml
open Tradecaml_web

let element id = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |]
```

Make up two minutes of prices so you have something to draw straight away.
Start at 1,000 cents and toss a coin each second. Heads, go up a cent.
Tails, go down a cent. The `42l` gives the coin tosses the same starting
point each time. That last letter is a small L.

```ocaml
let prices = Series.create ()
let time () = Series.last_x prices
let mid () = Series.last_y prices
let random = Gen.rng 42l
let next_price () = if Gen.next random < 0.5 then mid () -. 1. else mid () +. 1.

let () =
  Series.append prices Gen.start_time 1000.;
  for _ = 1 to 120 do
    Series.append prices (time () +. 1.) (next_price ())
  done

let chart = Chart.create ~parent:(element "chart") ~name:"ALP" prices
let () = Chart.set_time_range chart ~from:(time () -. 60.) ~until:(time ())
```

A `Series` keeps pairs of numbers. Time goes across the chart (`x`), price
goes up it (`y`). Write `mid ()` to ask for the latest price each time you
need it. A dot marks a number that can have a fraction, like `1.`, and the
maths that goes with it, like `+.`. A name with `~` tells you what you’re
giving a function. Here `~parent` says where to draw. The last line shows
just the most recent minute.

**Run `dune build` and reload the page after each step.** You should see a blue
line. Point at it to read an earlier price. The other boxes are still empty.

## Make the price move

Add this function at the end of the file. It writes a few words or a number
on the page.

```ocaml
let text id value = Jsx.set (element id) "textContent" (Jsx.str value)
```

Put the next two blocks together at the end of the file. Each time the
timer goes off, you’ll add a point to the chart.

```ocaml
let () =
  let step () =
    Chart.append chart (time () +. 1.) (next_price ());
```

Finish `step` by showing the price above the chart. The semicolon after
`Chart.append` tells OCaml to do this next. Then start the clock.

```ocaml
    text "mid" (Text.fixed 0 (mid ()))
  in
  step ();
  ignore (Jsx.meth Jsx.window "setInterval" [| Jsx.fn0 step; Jsx.num 1000. |])
```

The `in` ends the definition of `step`. The page calls it once, then
asks the browser to call it every 1,000 milliseconds. Each call adds a
second to our made-up clock. `Chart.append` adds the point to `prices` and
redraws the line. Don’t also call `Series.append` for that point.

Build and reload. Watch the number above the chart move by one cent each
second. The right end of the line goes with it.

## See who’s waiting to trade

A **bid** is a price someone will pay. An **ask** is a price someone will
sell for. We’ll put the highest bid one cent below the line and the lowest
ask one cent above it. Now you can see why we called the line `mid`.
It’s halfway between the two.

The list of amounts waiting at each price is the **order book**. A **ladder**
shows it with one price per row. Put this after the line that starts
with `let text`, before the timer.

```ocaml
let book = Depth.create ()
let ladder = Ladder.create book
let depth = Ladder_view.create ~parent:(element "ladder") ladder
let sizes = Gen.rng 7l
let shares () = 10 + int_of_float (Gen.next sizes *. 90.)

let quote () =
  let centre = int_of_float (mid ()) in
  Depth.clear book;
  for i = 1 to 20 do
    Depth.set book ~side:Bid ~price:(centre - i) ~size:(shares ());
    Depth.set book ~side:Ask ~price:(centre + i) ~size:(shares ())
  done;
  Ladder_view.changed depth;
  text "buy" ("Buy at " ^ string_of_int (Depth.best_ask book));
  text "sell" ("Sell at " ^ string_of_int (Depth.best_bid book))

let () = Ladder.set_centre ladder (Follow { margin = 4 })
```

`Depth` keeps the amounts. It counts whole price steps, called **ticks**.
Here a tick is one cent.
`quote` replaces the book with 20 prices on each side. It puts 10 to 99
shares at each price, then tells the ladder to redraw. `Follow` brings the
best prices back to the middle when they get near the edge.

Inside `step`, add this line just before `text "mid"`.

```ocaml
    quote ();
```

Build and reload. Look for the empty row at the middle price. Buyers are
on the left below it. Sellers are on the right above it. Check the buttons
against the two nearest rows. They show prices now, but don’t trade yet.
The two **Own** columns stay empty. They’re for orders you leave waiting.

## Buy and sell a share

To buy now, you pay the lowest asking price. To sell now, you take the
highest bid. The gap is called the **spread**. In our market it’s two cents.

A **ledger** keeps track of what you own and what you paid. Add these lines
after `Ladder.set_centre`, before the timer.

```ocaml
open Profit

let ledger = Ledger.create ~after:5. ~worth:[| 1. |]
```

The brackets hold one number for each stock. We have one stock, numbered 0.
One share gains one cent in value when its price goes up one cent. We’ll
use the five seconds when we look at profit.

Give the ledger the middle price before the first trade and every time the
price moves. Add this line just after `quote ();` in `step`.

```ocaml
    Ledger.price ledger ~time:(time ()) ~stock:0 (mid ());
```

Now add the following two blocks at the end of the file. A **lot** is the
smallest amount you can trade. Here it’s one share. A positive number of
lots means a buy, a negative number a sale. We pay no fees.

```ocaml
let trade lots price =
  Ledger.trade ledger ~time:(time ()) ~stock:0 ~lots ~price:(float_of_int price) ~fee:0.;
```

Finish the function by showing how many shares you hold. `Float_u.to_float`
turns the ledger’s answer into an ordinary number. Then tell the browser
what to do when you click each button. Read the price from the book at the
moment you click.

```ocaml
  let position = Float_u.to_float (Ledger.position ledger ~stock:0) in
  text "position" (Text.fixed 0 position)

let () =
  Jsx.listen (element "buy") "click" (fun _ -> trade 1. (Depth.best_ask book));
  Jsx.listen (element "sell") "click" (fun _ -> trade (-1.) (Depth.best_bid book))
```

We assume someone always replaces the share you take. Your clicks don’t
change the book or the next price.

Build and reload. Buy twice and sell once. **Position** should read 1.
Sell twice more and it reads −1. You’ve sold one share you didn’t own.
That’s called selling short. Buy once to get back to zero.

## Draw your profit

Buy at 1,001 when the middle price is 1,000. You’ve paid 1,001 cents for
a share we now value at 1,000. You’re down one cent. If the middle price
rises to 1,003, you’re up two cents. Sell at the bid of 1,002 and you keep
one cent.

Keep a record of what you’ve made so far. Put this just below `let ledger`.

```ocaml
let curve = Curve.create ~parts:4
let parts = Array.make 4 0.
let names = [| "At the trade"; "First 5 seconds"; "Holding"; "Fees" |]
let profit = Profit_view.create ~parent:(element "profit") ~names curve

let record () =
  Ledger.read ledger parts;
  Curve.record curve ~time:(time ()) parts;
  Profit_view.changed profit
```

`Ledger.read` fills four places in `parts`. They tell you how your trade price
compared with the middle, what happened in the first five seconds after each
trade, what other price moves were worth and what you paid in fees.
`Curve.record` saves those running totals. `Profit_view` draws their sum.

Add this line just after `Ledger.price` in `step` and just after
`Ledger.trade` in `trade`. Line it up with the call above it.

```ocaml
  record ();
```

The first call to `step` gives you a row of zeros. The curve measures
from its first row, so you’d miss the cost of the first trade if you
started recording after it.

Build and reload. Buy once and wait a few seconds. Your profit moves one
cent at a time. Sell once. The profit line goes flat even as ALP keeps
moving. **At the trade** should read −2, one cent for each click. Drag across
part of the line to see what happened just then. Press Escape to see the
whole result again.

## Use real prices

The place to start is [the Binance Spot example](../../test/md/binance_spot.ml).
It takes messages you’ve already read and turns them into changes to the
book and a list of trades. It doesn’t open a connection.

To use it, you still need to do three things.

1. Open a connection for live updates and request a **snapshot**, a copy of
   the book at one moment. Read the fields in each message and tell the
   example how big a tick and a lot are. It expects small message numbers.
   [The market data guide](../../src/md/README.md) explains how to make them
   fit in the browser and how to catch up if you miss one.
2. Replace the made-up history, timer and `quote` with data from that
   connection. Use `Session` to keep the book up to date. Copy it to the
   ladder only between messages, when `Session` says `Live` and both sides
   have a price. Pause the buttons while you wait.
3. Work out the middle from the best bid and ask. It can fall halfway
   between ticks. Use the same price units for the chart, the ledger and
   the buttons. Give the chart and ledger times in seconds, in order.

Check one update by hand. With a bid of 100 and an ask of 101, the line
should read 100.5, **Buy** should show 101 and **Sell** should show 100.
Change `Text.fixed 0` for the middle price to `Text.fixed 1` to show that
half step. The buttons still only record practice trades on your page.

## What to read next

- [Add a candle chart or a table of trades](../../src/web/README.md).
- [See how the four parts of profit add up](../../src/profit/README.md).
- [Follow one market through a whole trading terminal](../../demo/terminal.ml).
