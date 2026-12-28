[← everything in tradecaml](../../README.md#libraries)

# `slice`: find where a strategy loses money, and whether it’s just luck

Put your trades in a few charts: by time of day, by how long each one waited, by anything
you like. Pick a range in one chart, and the others show only those trades. Then ask how
often luck alone would look as good, or as bad.

[Try it](https://jackoregankenny.github.io/tradecaml/slice.html) on 60,000 made-up trades.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.slice` to
`libraries` in your `dune` file. This library does the sums and draws nothing. For the
charts themselves, use
[`Slice_view`](../web/README.md#linked-charts-of-your-trades).

## Pick some trades

Three trades, in two charts: how far apart the buying and selling prices were, and which
side we took. This is [an example you can run](../../examples/slice_example.ml):

```ocaml
open Slice
module F = Stdlib_upstream_compatible.Float_u

let () =
  let spread = Axis.cuts [| 2. |] in
  let side = Axis.names [| "Buy"; "Sell" |] in
  let t = Charts.create ~bins:[| Axis.bins spread; Axis.bins side |] in
  let trade ticks side profit =
    Charts.add t ~outcome:profit [| Axis.bin spread ticks; side |]
  in
  trade 1. 0 4.;
  trade 2. 0 (-6.);
  trade 3. 1 2.;
  (* Spreads of two ticks or more. *)
  Charts.select t ~chart:0 ~first:1 ~last:1;
  let #{ rows; total; _ } : Charts.group = Charts.kept t in
  assert (rows = 2 && F.to_float total = -4.);
  let #{ rows; total; _ } : Charts.group = Charts.bar t ~chart:1 0 in
  assert (rows = 1 && F.to_float total = -6.)
```

A tick is the smallest step a price can move. The two trades with a wide gap lost four ticks
between them, and the one we bought lost six.

(Add `stdlib_upstream_compatible`, which comes with the compiler, to `libraries` too. It
turns the answers into ordinary numbers.)

| Name | What it does |
|---|---|
| [`Axis`](axis.mli) | Decides which bar a value goes in, and writes the text under the chart |
| [`Charts`](charts.mli) | Holds the trades, takes your selections and adds up each bar |
| [`Luck`](luck.mli) | Tells you how often luck looks as good as what you picked |

## Is it just luck?

Look at enough charts and you will always find a bad hour or a bad stock, even when none of
it means anything. So `Luck` goes looking too, in a table where nothing can mean anything.

It slides the profits along, so that each trade gets the profit of a different one. Then it
hunts through the same charts for the range that stands out most. It does that again and
again. If it often finds something as striking as yours, yours may well be luck.

```ocaml
Charts.select t ~chart:0 ~first:2 ~last:4;
let luck = Luck.create t in
while Luck.rounds luck < 199 do Luck.run luck ~rows:100_000 done;
Luck.chance luck        (* 0.31: luck does this about a third of the time *)
```

Pick something first. With nothing selected, or no trades, there is nothing to count and that
loop would never end.

Sliding keeps good and bad spells together, because real trades come in spells. That
matters. We made 3,000 sets of trades where nothing means anything, and picked out the most
striking range in each. The usual test (is it more than two standard errors from average?)
called nearly every one real. `Luck` is meant to be fooled 5% of the time here, and this is
how often it was:

| The made-up trades | Looking in one chart | In up to two |
|---|---:|---:|
| Each one separate | 4.8% | 4.9% |
| Good and bad spells | 2.1% | 4.2% |
| Long spells | 2.7% | 5.1% |
| Spells, and a daily pattern in every chart | 5.1% | 5.9% |

To check it yourself, run `scripts/build.sh test/slice/test_luck.exe` and then
`_build/default/test/slice/test_luck.exe 3000`. It takes about 15 seconds.

## How fast is it?

With a million trades in six charts of 48 bars each:

| | Time |
|---|---:|
| Move the edge of a selection, and update every chart | 7.5 µs |
| Get a chart ready, once, when the pointer reaches it | 32 ms |
| Add one trade | 73 ns |
| One round of `Luck` over 100,000 trades | 2.0 ms |
| The same, looking in up to two charts | 3.0 ms |

A microsecond (µs) is a millionth of a second and a nanosecond (ns) a billionth. Moving a
selection takes no longer with more trades, because it only adds up bars and never goes back
to the trades. It makes no garbage for the computer to clean up either. New memory is only
needed to make room, for more trades, a wider chart or more rounds.

Measured on an M4 Pro laptop. To repeat it, run `scripts/bench.sh slice_bench`.

## Good to know

- **Add trades in time order.** `Luck` needs it to keep the spells together. You can’t change
  or remove a trade once it’s in.
- **Count money in ticks or cents.** Whole numbers add up exactly, as long as the number of
  trades times the biggest result stays under 2⁵² (about 4,500 trillion). Fractions can be
  off in the last digit.
- **If you don’t know a value, leave it out.** Use `-1` as its bar, which is what `Axis.bin`
  gives for a missing number (NaN). That trade stays out of that chart, and out of the
  others too while that chart has a selection.
- **A chart has 1 to 255 bars.** Each trade takes eight bytes, and one more for each chart.
- **The thin lines are too short when trades overlap.** The error in a `group` assumes that
  each trade is separate. `Luck` doesn’t.
- **`Luck` can still be fooled.** It looks in as many charts at once as you did. If you tried
  a hundred combinations and kept the best, it doesn’t know. It ignores ranges with fewer
  than 30 trades. Fifty trades can only slide 49 ways, so more rounds than that tell you
  nothing new. And a pattern that is real today may be gone tomorrow.

## How it’s tested

A second version, [written to be simple](../../test/slice/naive_charts.ml), goes back to every
trade for every answer. Both go through 7,000 random changes, natively and in JavaScript, and
must agree after each one. [`Luck` has one too](../../test/slice/naive_luck.ml), which moves
every profit by hand and tries every range. To run them, use
`scripts/build.sh @test/slice/runtest @test/slice/js`.
