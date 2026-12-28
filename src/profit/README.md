[← everything in tradecaml](../../README.md#libraries)

# `profit`: see how you’re doing, and why

Keep your profit over time and ask about any stretch of it. What did I make? What was the
worst fall, and how long did it take to get back? Was it good prices, or did I just get
lucky holding something that went up?

<picture>
  <source media="(prefers-color-scheme: light)" srcset="../../docs/img/profit-light.png">
  <img src="../../docs/img/profit-dark.png" alt="A made-up week of profit. Wednesday’s fall is selected: it lost 5,783, and the bars below show that 8,405 went on shares still held" width="100%">
</picture>

[Try it](https://jackoregankenny.github.io/tradecaml/profit.html) on a made-up week. Drag
across Wednesday’s fall, and the bars show that the loss came from holding on.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.profit` to
`libraries` in your `dune` file. This library does the sums and draws nothing. For the
chart itself, use [`Profit_view`](../web/README.md#profit-over-time).

## Where the money came from

You buy five shares for 99 cents when the market price is 100, and pay a fee of two cents.
Three seconds later the price is 98. A minute later it’s 103. This is
[an example you can run](../../examples/profit_example.ml):

```ocaml
open Profit
module F = Stdlib_upstream_compatible.Float_u

let () =
  (* One stock, counted in cents. The first 10 seconds count as "after". *)
  let ledger = Ledger.create ~after:10. ~worth:[| 1. |] in
  let curve = Curve.create ~parts:4 and parts = Array.make 4 0. in
  let price time cents =
    Ledger.price ledger ~time ~stock:0 cents;
    Ledger.read ledger parts;
    Curve.record curve ~time parts
  in
  price 0. 100.;
  (* Buy five lots for a cent less than the price, and pay two cents. *)
  Ledger.trade ledger ~time:1. ~stock:0 ~lots:5. ~price:99. ~fee:2.;
  price 4. 98.;
  price 60. 103.;
  let is part cents = assert (F.to_float (Ledger.part ledger part) = cents) in
  is Edge 5.;
  is After (-10.);
  is Holding 25.;
  is Fees (-2.);
```

You made 18 cents. The split shows how:

| Part | What it means | Here |
|---|---|---:|
| `Edge` | You got a better price than the market’s | +5 |
| `After` | The price moved in the first few seconds after you traded | −10 |
| `Holding` | It moved later, while you still held | +25 |
| `Fees` | What you paid | −2 |

So this trade was saved by holding on. If `After` keeps coming out negative, the people you
trade with may know something you don’t. If all your profit is `Holding`, you’re betting on
the price, whether you meant to or not.

The four parts always add up to your whole profit. You choose how many seconds count as
“after”, and one `Ledger` can follow many stocks.

Traders call the first three *spread capture*, *adverse selection* and *inventory profit*.
`Edge` and `After` together are the *markout*, which [`micro`](../micro/README.md) can
measure over several lengths of time at once.

## The worst fall

The example carries on. `Curve` has kept your profit at each moment, so ask it how bad things
got:

```ocaml
  let #{ drop; peak; trough; back } : Curve.fall = Curve.worst_fall curve ~first:0 ~last:2 in
  assert (F.to_float drop = 7. && peak = 0 && trough = 1 && back = 2)
```

You were down seven cents at row 1, and back at row 2.

| Call | What you get |
|---|---|
| `worst_fall` | The biggest drop from a high to a later low, and when you got back. Often called the maximum drawdown |
| `longest_below` | The longest time you spent below an earlier high |
| `range` | The lowest and highest your profit went |
| `row_at` | The row for a moment in time |

The first three take a first and last row, so you can ask about an hour, a day or a year.
Only what happens inside the stretch counts. `row_at` finds those rows from the time.

They stay quick however long you record. The worst fall in any stretch of ten million rows
takes about a millionth of a second to find, and each row takes 51 bytes with four parts.
Run `scripts/bench.sh profit_bench` to check.

(Add `stdlib_upstream_compatible`, which comes with the compiler, to `libraries` too. It
turns the answers into ordinary numbers.)

## Good to know

- **Record profit so far, not changes.** Then skipping a row never changes what you made
  in the end. A fall between two rows can’t be found, though, so record often.
- **Start with a row of zeros.** A stretch is measured from its first row, so without one,
  whatever you had made by then is left out.
- **The parts can be anything that adds up.** Use one for each strategy or each stock if that
  tells you more.
- **Count in cents or ticks.** Whole numbers add up exactly, to about 4,500 trillion.
- **Report the price before the trade.** `Edge` compares your trade with the last price you
  gave.
- **Yesterday’s position goes in with `carry`.** It comes in at the latest price, so it
  doesn’t look like profit.
- **Rows can’t be changed later.** If the exchange cancels a trade, start again and replay
  the day without it. Recording the opposite trade puts your position right, but the four
  parts then describe two trades that never happened.
