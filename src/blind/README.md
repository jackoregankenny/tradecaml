[← everything in tradecaml](../../README.md#libraries)

# `blind`: test a trading rule without looking ahead

Play a recorded day to your code one event at a time. If your rule tries to read ahead
in a price array, the compiler stops it. You can keep part of the day for one final test.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.blind` to
`libraries` in your `dune` file.
Open only [`Pure`](../pure/pure.ml) in your strategy code.

[This example](../../examples/blind_example.ml) joins the best buy price (bid) and
sell price (ask). It says how many lots, the units you trade in, to leave waiting at
each price without passing a limit on how much you hold.

```ocaml
open Pure

type seen = { bid : int; ask : int }

(* Join both sides with [size] lots, never holding more than [limit] either way. *)
let joiner ~size ~limit =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let { bid; ask } = Blind.Past.seen past in
    #{ bid; bid_size = Int.min size (Blind.Past.can_buy past ~limit);
       ask; ask_size = Int.min size (Blind.Past.can_sell past ~limit) })
```

| Name | What it does |
|---|---|
| [`Blind`](blind.mli) | Records a day, runs your rules on it and lets you use the same rules live |

[Try to cheat](https://jackoregankenny.github.io/tradecaml/blind.html) in the browser,
or read [the demo’s rule](../../demo/blind_market.ml).

## Try several prices at once

Use a ladder, a list of the amounts you want at each price. Here each price is one tick
from the next. A tick is the smallest price step.

```ocaml
(* [lots] at each of the best [levels] prices, so that some are already in the
   queue wherever the market goes next. *)
let layers ~levels ~lots ~limit =
  Blind.ladder ~start:(fun () -> ()) (fun () past quotes ->
    let { bid; ask } = Blind.Past.seen past in
    Blind.Quotes.limit quotes limit;
    if bid > Blind.no_bid && ask < Blind.no_ask then
      for i = 0 to levels - 1 do
        Blind.Quotes.bid quotes ~price:(bid - i) ~lots;
        Blind.Quotes.ask quotes ~price:(ask + i) ~lots
      done)
```

## Save part of the day for one test

Start `Blind.Recorder.create` with an empty [`Hindsight` record](../hindsight/README.md).
After each event, call `Blind.Recorder.see` with the time and what your rule can see.
Use whole numbers for times and delays in the same unit. Times may repeat.

Here `noon` splits the recording. Run as many rules as you like on the morning. Pick one
to test once on the afternoon. `post_only` means an order must wait or be refused.

```ocaml
let #(morning, afternoon) = Blind.split recorder ~from:noon in
let join = joiner ~size:3 ~limit:6 in
let result = Blind.run morning ~delay ~post_only:true join in
(* …try as many as you like… *)
let verdict = Blind.test afternoon ~delay ~post_only:true join in
(* Pay 0.30 of a tick per lot to take. Get 0.20 back for waiting. *)
Blind.(Result.profit verdict ~make:(Fee.per_lot (-0.20)) ~take:(Fee.per_lot 0.30))
```

A finished day can’t change. [`Cores.map`](../cores/README.md) can try many rules at once.

## What does not compile

A rule can remember its own work during a run. OxCaml calls the rule `stateless` because
it can’t reach outside for data that might change. It gets a view of the past. It never
gets the whole day. These checks happen at compile time and cost nothing during a run.

[Each mistake](../../test/blind_types) has a test against the
[full compiler message](../../test/blind_types/expected).

| The mistake | What the compiler says |
|---|---|
| Reading ahead in an array of prices | *This value is "immutable" […] However, the highlighted expression is expected to be "read_write".* |
| Asking the record, or another run, for the answer | *The value "Hindsight.fill" is "stateful" but is expected to be "stateless".* |
| Remembering something from the last run | as for the array |
| Using random numbers or the clock | *The value "Random.int" is "stateful" but is expected to be "stateless".* |
| Recording the live book, which at replay shows the closing book at every event | *The kind of Md.Depth.t must be a subkind of immutable_data.* |
| Keeping the view of the past, or a ladder's quotes, which move on without you | *This value is "local" to the parent region but is expected to be "global".* |
| Testing on the sealed afternoon twice | *This value is used here, but it is defined as once and has already been used.* |

Everything you call inside a rule must be marked `stateless`. `Pure` marks the parts
of the standard library that qualify. Its `=` and `<` work only on integers and other
values stored directly, since comparing whole structures can read things you shouldn’t.
Use `Float.(x < y)` and `String.equal`. You can use [`stats` averages](../stats/README.md),
[`micro` measures](../micro/README.md) and [`ta` calculations](../ta/README.md) directly.

## Why test only once

Try enough settings and the winner may have been lucky. [`sweep`](../../examples/sweep.ml)
tried 540 variations of a market maker, a rule that offers to buy and sell, on Nasdaq
on 30 December 2019. For each stock it chose the most profitable morning rule with at
least 50 trades. Only one of the six made money that afternoon.

| | Prices a side | Chosen for its morning | Its afternoon |
|---|---:|---:|---:|
| AAPL | 1 | +$9,038 | −$284 |
| SPY | 3 | +$11,950 | −$4,767 |
| INTC | 3 | +$2,852 | −$2,004 |
| MSFT | 3 | +$1,377 | +$153 |
| AMD | 1 | +$354 | −$67 |
| TSLA | 3 | +$14,559 | −$0.48 |

Each rule offered 100 or 1,000 shares at one or three prices per side. It reacted in
100 microseconds. The figures include a fee of 0.30 cents per share for taking an order
already there and a payment of 0.20 cents for waiting. Actual charges depend on how
much you trade there. `Blind.test` uses up the sealed recording, so you can’t go back
and choose a luckier setting in the same run.

## How orders trade

After each event say what you want to have waiting. `Blind` works out what to send.

| You ask for | What happens |
|---|---|
| The same price and size | Nothing is sent, and nothing loses its place |
| Fewer lots | They come off the back. The rest keep their place |
| More lots | The extra ones are a new order at the back |
| A new price | Every order moves, to the back of the new queue |

With a ladder, only orders at prices you dropped move to prices that need them. Move
the ladder one tick and the others keep their place. [`Hindsight`](../hindsight/README.md)
finds when a trade gets past everyone ahead of you and how much reaches you, without
replaying the whole wait.

**Your cancellation can arrive too late.** `delay` is the time between an event and
your response reaching the exchange. Both the old and new orders can trade. Checking
only your current position (how much you hold) can let you pass your limit.
`Past.can_buy` and `Past.can_sell` count everything that could still trade. Stay within
what they allow and the limit holds at any delay. For a ladder use `Quotes.limit`.

Taking means trading against waiting orders, best price first, up to your price. Any
remainder waits there. With `post_only` the whole order is refused if it would take.

You can’t take the same lot twice. The recording still shows it but it’s gone for you.
If you trade ahead of someone, they’re still waiting. Your next order at that price or
a worse one queues behind them too.

The last event ends the day. Orders due later never arrive. The test tries to close
what you hold against the remaining orders, best price first. `Result.unclosed` counts
the lots it couldn’t close. It values those at the last price it reached, or at your own
last trade if nothing was left. **Treat the profit as a guess when `unclosed` isn’t zero.**

`Result.worth` is before fees and `Result.profit` after. Set fees per lot or by value,
separately for waiting and taking. Closing pays the taking fee.

## At an exchange

Give the same rule a fresh [`Working.t`](../working/README.md) and a limit of four lots.
Here the exchange accepts both orders and the bid buys three lots. Only one more fits.

```ocaml
let orders = Working.create () in
let live = Blind.Live.start join orders ~limit:4 in
Blind.Live.see live ~time:0 { bid = 100; ask = 101 };
let #{ Working.id; price; total; _ } = Working.take orders in
Working.accepted orders id ~price ~left:total;
let #{ Working.id = ask; _ } = Working.take orders in
Working.accepted orders ask ~price:101 ~left:3;
Working.filled orders id ~price ~lots:3;
Blind.Live.see live ~time:1 { bid = 100; ask = 101 };
let #{ Working.side; total; _ } = Working.take orders in
assert (side = Buy && total = 1)
```

The rule can’t reach the connection or bypass that limit. Send messages in order and
pass replies to `Working` as they arrive. Report each fill (a trade on your order)
before reporting that the order has ended. `Live.see` keeps every event and time for
`Past`, so memory grows as long as the feed runs.

| In a test | At an exchange |
|---|---|
| You see a waiting order trade with the event that caused it | The report often comes later on another connection |
| A `post_only` order that would take disappears, even on a move | The exchange may leave it where it was or change the price |
| You never trade with yourself | A rising bid can reach your old ask before it moves. **Turn on the exchange’s self-match prevention** and report amounts removed with `Working.dropped` |

## Limits

- The compiler can’t tell where a number came from. A rule can still use a fixed list,
  string or number made from future prices. Keep prices in arrays or only in the day.
  Recording something at the right event doesn’t prove it was true then.
- Sealing prevents accidents. Whoever recorded the day has the data. Running the program
  again gives you another test.
- Nobody reacts to your orders. The bigger they are compared with the amounts shown,
  the less the result means. Hidden orders are missing.
- Someone you trade ahead of waits until their price shows nothing. Then the test forgets
  them. If they would have stayed, it favours a rule that comes straight back.
- If one event fills both sides, the bid counts first. Between events the rule can’t
  act, even on a clock.
- Auctions match orders together at one price. The test uses your own price, which can
  only be the same or worse. After a trading halt, some auction trades arrive up to a
  millisecond after the price. Cancelling in that gap can escape them.
- Money counts whole ticks in an `int`. Reaching 2³¹ in JavaScript raises an exception.
- `Obj.magic`, `unsafe_` functions, your own `external` declarations and reading a
  [`Column`](../colstore/column.mli) past the space you reserved can break all these
  compiler guarantees.

## How it's tested

Two slower programs work out trades without `Blind` or `Hindsight`. They must agree on
time, side, price, amount and whether the order waited or took. That checks the code
against these rules. An exchange may use different rules.

[One simulator](../../test/blind/simulator.ml) queues your orders with recorded ones
and moves them one by one in [made-up markets](../../test/blind/market.ml) with halts,
auctions and late reports. Run `scripts/build.sh @test/blind/runtest`.

[A separate replay](../../test/itch/naive.ml) checked 114 runs across 18 stocks on
30 December 2019, including 12 with halts. It followed up to five prices per side and
1,180,567 trades. [Prepare the files](../itch/README.md#tests-and-measurement), then run
`TRADECAML_DATA="$PWD/data" scripts/build.sh @test/itch/whole_day`.

## Speed

With those files, repeat the morning and afternoon test like this.

```sh
scripts/build.sh ./examples/sweep.exe
_build/default/examples/sweep.exe data/itch/busy.itch AAPL SPY INTC MSFT AMD TSLA
```

On 12 cores of an M4 Pro, 540 runs over SPY’s 1.35 million morning events took 3.9 seconds.
Most of that went on the half using three prices. On battery or with other work running
it can take twice as long.
