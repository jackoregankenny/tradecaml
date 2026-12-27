[← all libraries](../../README.md#libraries)

# `blind` · `tradecaml.blind`

Run trading strategies against a recorded day, and have the compiler refuse
the ones that could see the future.
[Try to cheat](https://jackoregankenny.github.io/tradecaml/blind.html) in the
browser, or read [that page's market maker](../../demo/blind_market.ml).

Link `(libraries tradecaml.blind)` and open nothing but
[`Pure`](../pure/pure.ml). A strategy is a function from the past to a quote:
the bid and the ask it wants working now. From
[the example](../../examples/blind_example.ml):

```ocaml
open Pure

type seen = { bid : int; ask : int }

(* Join both sides of the market, holding at most [limit] either way. *)
let joiner ~limit =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let { bid; ask } = Blind.Past.seen past in
    let held = Blind.Past.position past in
    #( (if held < limit then bid else Blind.no_bid),
       if held > -limit then ask else Blind.no_ask ))
```

Record a day as it happens, with whatever your strategies may look at. Then
study part of it, and keep the rest sealed for one test:

```ocaml
let #(morning, afternoon) = Blind.split recorder ~from:noon in
let result = Blind.run morning ~delay ~post_only:true (joiner ~limit:3) in
(* …try as many as you like… *)
let verdict = Blind.test afternoon ~delay ~post_only:true (joiner ~limit:3) in
```

## What does not compile

A backtest that knows something it shouldn't have looks brilliant, and nothing
crashes. These are the usual ways it happens. Each is a program in
[the tests](../../test/blind_types), checked against
[the compiler's full message](../../test/blind_types/expected).

| The mistake | What the compiler says |
|---|---|
| Reading ahead in an array of prices | *This value is "immutable" […] However, the highlighted expression is expected to be "read_write".* |
| Asking the record, or another run, for the answer | *The value "Hindsight.fill" is "stateful" but is expected to be "stateless".* |
| Remembering something from the last run | as for the array |
| Using random numbers or the clock | *The value "Random.int" is "stateful" but is expected to be "stateless".* |
| Recording the live book, which at replay shows the closing book at every event | *The kind of Md.Depth.t must be a subkind of immutable_data.* |
| Keeping the view of the past, which moves on without you | *This value is "local" to the parent region but is expected to be "global".* |
| Testing on the sealed afternoon twice | *This value is used here, but it is defined as once and has already been used.* |

None of this is checked at run time, so it costs nothing. A strategy is a
`stateless` function: OxCaml then gives it no way to reach mutable data it
wasn't handed. The day is not something it is handed.

## Why the afternoon is sealed

Types can't see where a number came from. Try enough settings on one morning
and the best will look good by luck.

[`sweep`](../../examples/sweep.ml) tries 270 variations of one market maker on
the morning of a real Nasdaq day, 30 December 2019. It keeps the best of those
with at least 50 trades, and tests that one on the afternoon:

| | Chosen for its morning | Its afternoon |
|---|---:|---:|
| AAPL | +1,020 | −254 |
| SPY | +1,147 | −213 |
| INTC | +329 | −211 |
| MSFT | +148 | +20 |
| AMD | −44 | +30 |
| TSLA | +1,320 | −1,999 |

Those are cents before fees, trading one share at a time and reacting in 100
microseconds. Four of the five that made money in the morning lost money in the
afternoon. `Blind.test` uses up the sealed day, so you find that out once and
can't go back for a luckier setting.

To repeat it, [cut out the stocks](../itch/README.md#tests-and-measurement) and
run:

```sh
scripts/build.sh ./examples/sweep.exe
_build/default/examples/sweep.exe data/itch/busy.itch AAPL SPY INTC MSFT AMD TSLA
```

On an M4 Pro's 12 cores the 270 runs over SPY's 1.35 million morning events
take about a second.

## How orders trade

Orders are for one lot, and trade when [`Hindsight`](../hindsight/README.md)
says a real one would have: after everyone ahead of it in the queue. That
takes O(log n) however long it rests, so a run costs little more than calling
the strategy.

- **`delay`** is the time from an event to your reaction reaching the
  exchange. The market moves on meanwhile.
- **A new price means the back of the queue.** Keeping the same one costs
  nothing.
- **Too late is too late.** If your order trades before your cancel gets
  there, you own it. So a cancelled order and the next one can both trade.
  `Past.buying` and `Past.selling` count every order that still could, which is
  what [a position limit that holds](../../examples/sweep.ml) has to add up.
- **The day ends with its last event.** An order that would arrive after it
  never does. What is still held is priced at the best price to close it at.
- **`post_only`** orders are refused if they would trade on arrival. Others
  take the price that is showing.

A finished day never changes, so many strategies can use it at once:
[`Cores.map`](../cores/README.md) spreads them over the machine.

## Limits

- Data that can never change can still be captured: a list, a string, a number
  you worked out from the day. Keep prices in arrays, or only in the day.
- The sealed day guards against accident. Whoever recorded it has the data,
  and running the program again unseals it.
- What you record for an event is up to you. `Blind` checks that it was
  recorded when the event happened, not that it was true then.
- Orders are tiny and nobody reacts to them. Hidden orders aren't seen, and
  there are no fees: `Result` counts trades, so take them off yourself.
- If one event fills your bid and your ask, the bid counts first.
- Money is an `int` of ticks. In JavaScript that stops at 2³¹, and a run that
  gets there raises an exception.
- Strategies act on events. Between two there is nothing to act on, not even
  the clock.
- Everything a strategy calls must be marked `stateless`. The standard library
  isn't yet, so [`Pure`](../pure/pure.ml) redeclares the parts that qualify.
  Its `=` and `<` compare ints and other immediate values only, because
  comparing whole structures can look inside things a strategy shouldn't.
  Write `Float.(x < y)` and `String.equal`. Of this kit, the
  [`stats`](../stats/README.md) averages, the [`micro`](../micro/README.md)
  measures and the [`ta`](../ta/README.md) kernels can be used inside a
  strategy as they are.
- `Obj.magic`, `unsafe_` functions, your own `external`s and reading a
  [`Column`](../colstore/column.mli) past what you reserved can break any promise
  a type makes, including these.
