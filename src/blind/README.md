[← all libraries](../../README.md#libraries)

# `blind` · `tradecaml.blind`

Run trading strategies against a recorded day, and have the compiler refuse
the ones that could see the future.
[Try to cheat](https://jackoregankenny.github.io/tradecaml/blind.html) in the
browser, or read [that page's market maker](../../demo/blind_market.ml).

Link `(libraries tradecaml.blind)` and open nothing but
[`Pure`](../pure/pure.ml). A strategy is a function from the past to a quote:
the bid and the ask it wants working now, and how many lots of each. From
[the example](../../examples/blind_example.ml):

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

To work several prices a side, say what you want at each with a ladder:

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

Record a day as it happens, with whatever your strategies may look at. Then
study part of it, and keep the rest sealed for one test:

```ocaml
let #(morning, afternoon) = Blind.split recorder ~from:noon in
let join = joiner ~size:3 ~limit:6 in
let result = Blind.run morning ~delay ~post_only:true join in
(* …try as many as you like… *)
let verdict = Blind.test afternoon ~delay ~post_only:true join in
(* 0.30 cents a share to take, 0.20 back for resting. *)
Blind.(Result.profit verdict ~make:(Fee.per_lot (-0.20)) ~take:(Fee.per_lot 0.30))
```

## At an exchange

Keep the strategy you just tested. Give it a fresh
[`Working.t`](../working/README.md) and a limit of four lots. Here the
exchange accepts both orders, then fills the bid.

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

Only one more lot can fit. A `stateless` strategy can't reach the connection
or get round that limit. Send the messages in order and tell `Working` what
the exchange says as you hear it, each order's fills before its end.
`Live.see` keeps every event and its time for `Past`, so memory grows with the
length of the feed.

The code is the same. The exchange isn't, in three ways:

- In a run the strategy sees a resting order's fill with the event that caused
  it. Live, the fill usually comes later, on another connection.
- In a run a post-only order that would trade is gone, even one that was only
  moving. Yours may refuse the move and leave the order where it was, or reprice it.
- A run never trades with itself. Live, when both your quotes move up, the bid can
  reach your old ask before that has moved. Turn on the exchange's self-match
  prevention, and report what it takes off with `Working.dropped`.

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
| Keeping the view of the past, or a ladder's quotes, which move on without you | *This value is "local" to the parent region but is expected to be "global".* |
| Testing on the sealed afternoon twice | *This value is used here, but it is defined as once and has already been used.* |

None of this is checked at run time, so it costs nothing. A strategy is a
`stateless` function: OxCaml then gives it no way to reach mutable data it
wasn't handed. The day is not something it is handed.

## Why the afternoon is sealed

Types can't see where a number came from. Try enough settings on one morning
and the best will look good by luck.

[`sweep`](../../examples/sweep.ml) tries 540 variations of one market maker on
the morning of a real Nasdaq day, 30 December 2019. It keeps the most
profitable of those with at least 50 trades, and tests that one on the
afternoon:

| | Prices a side | Chosen for its morning | Its afternoon |
|---|---:|---:|---:|
| AAPL | 1 | +$9,038 | −$284 |
| SPY | 3 | +$11,950 | −$4,767 |
| INTC | 3 | +$2,852 | −$2,004 |
| MSFT | 3 | +$1,377 | +$153 |
| AMD | 1 | +$354 | −$67 |
| TSLA | 3 | +$14,559 | −$0.48 |

It rests 100 or 1,000 shares at one price a side or at three, and reacts in 100
microseconds. These are profits after fees of 0.30 cents a share to take and a
rebate of 0.20 for resting. What a real exchange charges depends on how much
you trade there. All six made money in the morning, and only one did in the
afternoon. `Blind.test` uses up the sealed day, so you find that out once and
can't go back for a luckier setting.

To repeat it, [cut out the stocks](../itch/README.md#tests-and-measurement) and
run:

```sh
scripts/build.sh ./examples/sweep.exe
_build/default/examples/sweep.exe data/itch/busy.itch AAPL SPY INTC MSFT AMD TSLA
```

On an M4 Pro's 12 cores the 540 runs over SPY's 1.35 million morning events
take 4.3 seconds, most of it for the half that work three prices. On battery, or
with the machine doing anything else, it can take twice that.

## How orders trade

Say what you want working after each event, and `Blind` sends the messages
that turn what you have into that:

| You ask for | What happens |
|---|---|
| The same price and size | Nothing is sent, and nothing loses its place |
| Fewer lots | They come off the back. The rest keep their place |
| More lots | The extra ones are a new order at the back |
| A new price | Every order moves, to the back of the new queue |

A ladder does this at each price. Only orders at a price it has dropped move, to
one that needs them, so when the market moves a tick the rest keep queueing.

An order trades when [`Hindsight`](../hindsight/README.md) says a real one
would have: after everyone ahead of it in the queue, and only as many lots as
got that far. Looking that up doesn't depend on how long the order rests, so
a run costs little more than calling the strategy.

- **`delay`** is the time from an event to your reaction reaching the
  exchange. The market moves on meanwhile.
- **Too late is too late.** Lots that trade before your cancel gets there are
  yours. So a cancelled order and the next one can both trade, and a limit that
  only looks at the position gets broken. `Past.can_buy` and `Past.can_sell`
  count everything that could still trade, so a strategy that never asks for
  more than they say can't break it, whatever the delay. A ladder just gives
  `Quotes.limit` the limit.
- **Taking** goes through the book a price at a time, as far as your own price,
  and the rest waits there. With `post_only` an order that would take is
  refused instead.
- **Nothing trades twice.** The recorded market doesn't know you were there, so
  each lot you trade is one that somebody in it traded or still shows. Take an
  offer and it goes on showing, but it is gone for you. Trade ahead of
  somebody and they are still waiting, so your next order there or at a worse
  price queues behind them too. Forget either and a strategy that keeps asking
  for more looks better than it is.
- **The day ends with its last event.** An order that would arrive after it
  never does. What you still hold is closed against the book that is left,
  best price first. `Result.unclosed` says how many lots that was too few for.
- **Fees** differ for lots that rested and lots that took, by the lot or by
  value. `Result.worth` is before them and `Result.profit` after. Closing pays
  to take.

A finished day never changes, so many strategies can use it at once:
[`Cores.map`](../cores/README.md) spreads them over the machine.

## How it's tested

Two slower models work the trades out for themselves, without asking `Blind` or
`Hindsight`. They have to agree on every one: when, which side, what price, how
many lots, and whether they rested or took. That checks the code against the
rules above, not the rules against an exchange.

- [A market with everyone in it](../../test/blind/simulator.ml) puts your
  orders in a queue with the recorded ones and moves them one at a time. It
  runs on [made-up markets](../../test/blind/market.ml) with halts, auctions
  and late reports. `scripts/build.sh @test/blind/runtest`
- [A plain replay](../../test/itch/naive.ml) follows 114 runs over
  30 December 2019 in 18 stocks, 12 of which had halts, working up to five
  prices a side: 1,180,567 trades. With
  [the data](../itch/README.md#tests-and-measurement),
  `TRADECAML_DATA="$PWD/data" scripts/build.sh @test/itch/whole_day`

## Limits

- Data that can never change can still be captured: a list, a string, a number
  you worked out from the day. Keep prices in arrays, or only in the day.
- The sealed day guards against accident. Whoever recorded it has the data,
  and running the program again unseals it.
- What you record for an event is up to you. `Blind` checks that it was
  recorded when the event happened, not that it was true then.
- Nobody reacts to your orders, however large. The bigger they are next to
  what the market shows, the less a result means. Hidden orders aren't seen.
- Whoever you trade ahead of waits at their price until it shows nothing. Then
  they are forgotten, as if they had given up on it like everyone else. If they
  would have stayed, `Blind` is too kind to a strategy that comes straight back.
- If one event fills your bid and your ask, the bid counts first.
- Auctions are rough. You trade at your own price instead of the auction's, which
  can only have been better. After a halt the exchange reports some of an
  auction's trades up to a millisecond after its price, and an order cancelled
  in between escapes them.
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
