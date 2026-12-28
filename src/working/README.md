[← all libraries](../../README.md#libraries)

# `working` · `tradecaml.working`

Keep track of your own orders in one instrument on one exchange. Say how
many lots you want at each price in ticks, then take the messages in order
and send them on one connection. From [the tests](../../test/working/test_working.ml):

```ocaml
open Working

let () =
  let w = Working.create () in
  Working.want w Buy ~price:99 ~lots:10;
  Working.update w ~limit:50;
  let #{ id; action; side; price; total } = Working.take w in
  assert (action = New && side = Buy && price = 99 && total = 10);
  (* … send it, and hear back. *)
  Working.accepted w id ~price:99 ~left:10;
  Working.filled w id ~price:99 ~lots:4;
  assert (Working.position w = 4 && Working.could_buy w = 6)
```

## Orders and limits

Each `update` replaces the whole ladder. Call `discard` to abandon a
partly built one. Reductions come off the back. Orders at unwanted prices
move whole where they can. New orders fill the gaps the limit allows.
For individual orders use `place` and `change` on a separate `t` with
your own limits.

`wanted` assumes every message succeeds. For risk, `could_buy` and
`could_sell` count the most each order could still trade, including
changes on their way. Lowering a limit cannot recall a fill.

Report every fill and answer in arrival order. Answers for one order must
follow send order: if your broker can turn down a change before answering
the one ahead of it, hold that answer back. An order that has all traded
still counts while a change already sent could give it more. Nasdaq
ignores such a change, so there you call `closed`.

After a disconnect, call `found` with what is left plus any fills you have
yet to report, then report those. A fill counts even after the order
finishes, but by then its lots may have been used for another. Call
`adjust` for a position you started with or a trade the exchange cancels.
See [the interface](working.mli) for all the rules.

## How it works

Each side keeps a short array of prices, best first. Orders at each price
keep their send order, even after a refused move. Repeating a side's
requests in the same order is one pass over them. It looks at the orders
again only if one isn't where it was expected, the limit has fallen below
what could trade, or there is room for lots that are still missing.

The low bit of each id gives its side. The next bits index a table of
live orders. New ids skip occupied entries. A ring holds slots in send
order. When an order finishes or is found, the ring skips its remaining
entries on the way out or compacts them away before growing. Pools grow
with peak demand. Use one domain at a time.

Totals must fit an `int` (32 bits in JavaScript). Before sending anything,
`update` allows for one message per live order and one new order per
request, including room for skipped ids. Unless the limit bounds exposure
within an `int`, current exposure plus requests must fit on each side.
These conservative checks can raise `Invalid_argument` near the integer limit.
Cash is counted in a float, exact to 2^53, so that in a browser a large trade
still counts towards your position.

## Measurements

Two runs of `scripts/bench.sh bench_working` on an Apple M4 Pro on mains power.
Each run measures a million iterations after warming the pools. The
[benchmark](../../bench/bench_working.ml) includes five calls to `want`
for both ladder cases. Moving a tick keeps four orders in place. Moves
and replacements include taking and acknowledging the message.

| Operation | Run 1 (ns/op) | Run 2 (ns/op) | Minor words/op |
|---|---:|---:|---:|
| Five bids unchanged | 17.0 | 15.8 | 0.00000 |
| Five bids move one tick | 126.0 | 124.6 | 0.00000 |
| Fill and replace one bid | 97.4 | 94.9 | 0.00000 |
