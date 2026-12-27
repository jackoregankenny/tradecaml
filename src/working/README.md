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

- Each `update` replaces the whole ladder. Reductions come off the back.
  Orders at prices you leave out move whole where they can. A new order
  supplies any shortfall the position limit allows. To manage individual
  orders instead, use `place` and `change` on a separate `t` with your own limits.
- `wanted` assumes every message succeeds. For risk, `could_buy` and
  `could_sell` count the most each order could still trade, including
  changes on their way. Lowering a limit cannot recall a fill.
- Report fills and answers in arrival order. Answers for one order must
  follow send order. A fill counts even after the order finishes.
  After a disconnect, call `found` first and report the fills you missed after.
  [The interface](working.mli) gives the message and recovery rules.
- Totals must fit an `int` (32 bits in JavaScript). Overflow raises
  `Invalid_argument`. One instance can issue `max_int / 2` orders and
  sequence `max_int` messages, counting each change of price by `found` too.

Use only ids returned by this instance. Each id includes a side bit.
Working checks it for live orders and the latest 4,096 order numbers.
For older finished orders it checks only the number. **An invented id
with the opposite side bit can then pass as a late fill.** Validate
exchange ids against your own records before reporting such fills.

## How it works

Binary trees on integer keys index live orders, prices and the first
untaken message of each order. During an update each price branch records
the largest shortfall below it. A move can skip a whole range of prices
where it would have to split the order. The pools grow with peak live
orders, unanswered messages and requested prices. Use one domain at a time.

## Tests and measurements

Run `JOBS=2 scripts/build.sh @test/working/runtest @test/working/js` for
native and Node checks. [The benchmark](../../bench/bench_working.ml)
includes the five calls to `want` in each ladder update. A one-tick move
reuses one order and keeps four in place. Both the move and the replacement
include taking and acknowledging the message.

One run of `scripts/bench.sh bench_working` on an Apple M4 Pro on battery,
one million operations each after warming the pools:

| Operation | ns/op | Minor words/op |
|---|---:|---:|
| Five bids unchanged | 209.4 | 0.00000 |
| Five bids move one tick | 359.0 | 0.00000 |
| Fill and replace one bid | 166.4 | 0.00000 |
