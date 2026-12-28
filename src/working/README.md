[← everything in tradecaml](../../README.md#libraries)

# `working`: keep your orders where you want them

Say how much you want to buy and sell at each price. It works out which orders to send,
move and cancel on one exchange for one stock or other item. You send the messages and
pass back the replies.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.working` to
`libraries` in your `dune` file.

In [this test](../../test/working/test_working.ml) you ask to buy ten lots, the units
you trade in. Four trade and six could still trade. Prices count ticks, the smallest
steps a price can move.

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

| Name | What it does |
|---|---|
| [`Working`](working.mli) | Tracks your orders and your position, the number of lots bought less the number sold |

## Change all your orders together

1. Call `want` for each price, then `update` once. **Each update replaces the whole list.**
   Leave out a price to cancel there. Call `discard` if you stop halfway through a list.
2. While `unsent` is positive, call `take` and send each message in order on one connection.
3. Report every fill (a trade on your order) and reply in arrival order. For each order,
   replies must follow send order. If a broker refuses a change before answering the
   previous one, hold that reply back until the earlier one comes.

Reductions start with the last order sent to that price. The others keep their place.
It moves whole orders from unwanted prices where it can, then adds what your limit allows.

For one order at a time use `place` and `change` on a separate `Working.t`.
**You must enforce your own limits there.**

## How much could still trade

| Call | What it counts |
|---|---|
| `wanted` | What will be waiting if every message succeeds and nothing else trades |
| `could_buy` and `could_sell` | The most that could still trade on each side, including changes on the way |

Use the last two to check risk. Lowering a limit can’t undo a trade. Even an order that
has all traded still counts if a change on the way could add more. Some exchanges ignore
such changes, as Nasdaq’s OUCH protocol does. There, call `closed` once nothing is left.

**Report fills before closing an order.** A late fill still counts, but another order
may have used the room and you could pass your limit.

After a disconnect, first find out what the exchange still has. Make sure nothing you sent
earlier can still take effect. Then call `found` with the amount left **plus** any fills you
haven’t reported yet, and report those fills.

Use `adjust` for a starting position or to reverse a trade the exchange cancels.

## Limits

Use one OCaml worker (a domain) at a time. Totals must fit an `int`, 32 bits in JavaScript.
Before queuing anything, `update` checks for room for one message per live order, one
new order per request and any ids it has to skip. Unless the limit keeps the amount
that could trade within an `int`, that amount plus all requests must fit on each side.
These checks can raise `Invalid_argument` near the maximum.

It keeps cash as a floating-point number. [`cash`](working.mli) raises `Invalid_argument`
if the absolute balance exceeds `max_int`. It also raises if the value of a trade or
the balance ever reaches 2⁵³ in either direction. Large trades still count towards your
position, even in a browser.

## Tests and speed

[The tests](../../test/working/test_working.ml) cover changes and replies. Each side
keeps prices best first and orders in send order, even after a refused move. Repeating
the same requests in order takes one pass. It checks orders again if one is out of place,
the limit now allows less than could trade, or there’s room for missing lots. It reuses
space up to the most it has needed.

Run `scripts/bench.sh bench_working`. These two runs on an Apple M4 Pro on mains power
each timed a million rounds after warming up. The [first two cases](../../bench/bench_working.ml)
ask to buy at five prices with five `want` calls. Moving one tick leaves four orders in
place. Moves and replacements include taking and acknowledging the message. Times are
nanoseconds per operation. The last column counts new memory for small objects.

| Operation | Run 1 (ns/op) | Run 2 (ns/op) | Minor words/op |
|---|---:|---:|---:|
| Five bids unchanged | 17.0 | 15.8 | 0.00000 |
| Five bids move one tick | 126.0 | 124.6 | 0.00000 |
| Fill and replace one bid | 97.4 | 94.9 | 0.00000 |
