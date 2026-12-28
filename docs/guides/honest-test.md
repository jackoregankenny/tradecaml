[← everything in tradecaml](../../README.md#libraries)

# Test a strategy without fooling yourself

<!-- code: examples/honest_test.ml -->

You try trading at 32 different times of day. The best one makes 61 ticks in 100 days.
A tick is the smallest step a price can move. How much of that profit would
you count on seeing again?

Here you can check your answer. You make up the market, so you know what
the rule is worth. Then you run a *backtest*, a replay of past days to see
what your rule would have done.

[Set up OxCaml](../building.md#install), then run [the program](../../examples/honest_test.ml)
from the top of the repository. You don’t need a data file.

```sh
scripts/build.sh examples/honest_test.exe
_build/default/examples/honest_test.exe
```

A seed is the starting number for the random draws. I used 1 for this run
and 2, 3, 4 and 5 to check it. I chose those numbers in order before seeing
any results. To repeat the second run, use `_build/default/examples/honest_test.exe 2`.

## 1. Could you have known that price?

Someone is waiting to buy at 98 and someone else to sell at 102. You step
in between. Your *bid* is 99 to buy one share. Your *ask* is 101 to sell
one. Now anyone who wants to trade right away gets a better price from you.

Each day has 32 slots. In each slot a coin toss decides whether a buyer or
a seller comes along. You put your offers up for just one slot. One trades
and you cancel the other. At the end of the day you sell the share you
bought, or buy back the share you sold. That’s called closing.

Suppose you have an array of daily prices. You decide to skip the bid if
tomorrow’s price is below 100. It’s easy to make the same mistake by
getting a date wrong.

```ocaml wrong
let maker slot (prices : int array) day =
  let open Pure in
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let size = if Blind.Past.time past = slot then 1 else 0 in
    let bid_size = if prices.(day + 1) < 100 then 0 else size in
    #{ bid = 99; bid_size; ask = 101; ask_size = size })
```

OxCaml [refuses that rule](../../test/blind_types/tomorrow.ml).

```
File "tomorrow.ml", line 5, characters 22-28:
5 |     let bid_size = if prices.(day + 1) < 100 then 0 else size in
                          ^^^^^^
Error: This value is "immutable"
         because it is used inside the function at file "tomorrow.ml", lines 3-6, characters 39-56
         which is expected to be "stateless".
       However, the highlighted expression is expected to be "read_write".
```

The compiler points at `prices`. [`blind`](../../src/blind/README.md) asks for
a `stateless` rule. It can’t read entries in an array you bring in from outside,
even if you only want yesterday’s price. It can use what the replay has shown
it so far. Here all you need is the time.

```ocaml
let maker slot =
  let open Pure in
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let size = if Blind.Past.time past = slot then 1 else 0 in
    #{ bid = 99; bid_size = size; ask = 101; ask_size = size })
```

A size of zero takes your offer down. `Pure` gives you operations you can
use inside the rule. The compiler can’t tell where a number came from.
You can still fool yourself by passing in tomorrow’s price as a plain number.

The program records each order with [`Hindsight`](../../src/hindsight/README.md).
`Blind.Recorder.see` gives the rule the time after each event. On the first
day, try slot 1.

```text
1. Seed 1, day 1, slot 1. Sold at 101, closed at 97. +4 ticks.
```

You got 101 for the share and paid 97 to buy it back.

## 2. Did you just keep the lucky one?

Give all 32 rules the same 100 days. Keep the one that made the most.
If two tie, keep the earlier slot. Orders arrive at once here (`delay:0`)
and must wait for someone else to trade with them (`post_only:true`).

```ocaml
let play day rule = Blind.run day ~delay:0 ~post_only:true rule

let choose days =
  let score slot =
    let rule = maker slot in
    Array.fold_left (fun sum day -> sum + profit (play day rule)) 0 days
  in
  let best = ref 1 and total = ref (score 1) in
  for slot = 2 to slots do
    let ticks = score slot in
    if ticks > !total then (best := slot; total := ticks)
  done;
  !best, !total
```

Keep the next 500 days for that one rule. `Blind.split` seals everything
from the time you give it. With `min_int`, that’s the whole day.
`Blind.test` uses it up. [A second use won’t compile](../../test/blind_types/twice.ml).
You can still make the same recording again.

Here one trade and its close make up a whole day. Check that you traded
one share and could close it. If there’s nobody to trade with at the close,
`blind` has to guess what the share was worth. `worth` counts profit before fees.

```ocaml
let profit (result : Blind.Result.t) =
  assert (result.bought + result.sold = 1 && result.unclosed = 0);
  Blind.Result.worth result
```

Save each result with the side you traded, buy or sell. Keep the daily
figures in order too. You’ll use both in a moment.

```ocaml
let test random rule trades =
  Float.Array.init 500 (fun _ ->
    let #(_, sealed) = Blind.split (record random ~half_spread:1) ~from:min_int in
    let result = Blind.test sealed ~delay:0 ~post_only:true rule in
    let outcome = float (profit result) in
    let side = if result.bought = 1 then 0 else 1 in
    Charts.add trades ~outcome [| side |];
    outcome)
```

```text
2. Slot 32 won out of 32. +0.610 ticks/day over 100 days, +0.072 over the next 500.
```

The average fell by 0.538 ticks a day. On real data that difference
wouldn’t tell you exactly how much was luck. Here you can do the sums.

```ocaml
  let mid = 95 + Random.State.int random 11 in
  let bid = mid - half_spread and ask = mid + half_spread in
```

At the close, draw a fresh number for the midpoint between bid and ask.
Every whole number from 95 to 105 is equally likely. The average is 100,
whatever happened in your slot. The gap between bid and ask is called
the *spread*. Half that gap is one tick here.

- Buy at 99 and you sell at the closing bid, 99 on average.
- Sell at 101 and you buy back at the closing ask, 101 on average.

**Every slot is worth zero on average.** All 61 ticks were luck. So were
the 36 ticks you made over the next 500 days.

## 3. Should you stop buying?

Use [`slice`](../../src/slice/README.md) to put the 500 trades in two groups.
Bar 0 holds buys and bar 1 holds sells. Here’s where you pass the winning
rule and that empty chart to the test.

```ocaml
  let slot, total = choose days in
  let rule = maker slot in
  let trades = Charts.create ~bins:[| 2 |] in
  let results = test random rule trades in
```

Pick the side with the lower average. How often could you find something
that stands out as much by chance?

`F.to_float` turns the answers into ordinary OCaml numbers.

```ocaml
open Slice
module F = Stdlib_upstream_compatible.Float_u
```

```ocaml
  let buys = Charts.bar trades ~chart:0 0 and sells = Charts.bar trades ~chart:0 1 in
  let buy_mean = F.to_float buys.#mean and sell_mean = F.to_float sells.#mean in
  let worst = if buy_mean < sell_mean then 0 else 1 in
  Charts.select trades ~chart:0 ~first:worst ~last:worst;
  let luck = Luck.create trades in
  Luck.run luck ~rows:(199 * Charts.length trades);
```

`Luck.chance` gives you the share of searches that did at least as well.

```text
3. 239 buys averaged -0.130 ticks. 261 sells averaged +0.257 ticks.
   Luck found a result at least as unusual 16.0% of the time.
```

`Luck` slides the profits along the rows, wrapping at the end. That gives
each trade another trade’s profit and keeps winning and losing spells
together. Add the trades in time order for that to work.

On each slide it searches the chart again. It looks for an average far
from the overall average, in either direction, allowing for group size.
On 31 of 199 slides it found something at least as striking. Count your
own result too and that’s 32 out of 200. That’s quite common. If you drop
buys now, you’ve made a new rule and you need fresh days to test it.
`Luck` can’t account for other searches you tried and threw away.

## 4. How long would a change take to show?

Keep the rule as it is. Pretend you’re trading live. Starting on day one,
widen the closing spread from two ticks to six. Now you sell for two ticks
less or pay two ticks more to buy back. That costs you two ticks a day.

Give [`still`](../../src/still/README.md) the 500 test days. You picked
the rule for doing well on the first 100, so those would make an unfair
comparison. Each new day, `still` checks where the day’s profit comes
in the order of all the results so far.

```ocaml
  let monitor = Still.create results in
```

Ask how long a fall of two ticks might take to spot.

```ocaml
  let wait = Still.wait monitor ~worse:2. in
```

Then play one new day at a time. Stop at the first alarm or after 200 days.

```ocaml
      let day = Blind.finish (record random ~half_spread:3) in
      Still.add monitor (float (profit (play day rule)));
      if F.to_float (Still.chance monitor) <= 0.05 then
        Printf.printf "First alarm on day %d.\n" (Still.length monitor)
      else next ()
```

```text
4. Two ticks worse per day. Estimated wait of 34 days. First alarm on day 26.
```

The estimate means you’d expect about half the alarms by day 34. Here
you paid the wider spread 26 times before you heard anything.

Why 0.05? Suppose nothing changes. Every ordering of the test and live
results together must be equally likely, and every result must differ.
Under those conditions the chance of **ever** getting a false alarm for
this rule is at most 1 in 20, even if you look every day.

**Our days tie.** For ties, `still` has simulations only. A change for the
better can set off the alarm too. The alarm can’t tell you why.

## Try another seed

Here’s what happened when I ran the whole test four more times.

| Seed | Winning slot | First 100, ticks a day | Next 500, ticks a day | Luck matched the gap | Alarm day |
|---:|---:|---:|---:|---:|---:|
| 2 | 20 | +0.800 | −0.158 | 56.5% | 34 |
| 3 | 28 | +0.560 | −0.074 | 3.0% | 43 |
| 4 | 1 | +0.890 | −0.132 | 46.0% | 40 |
| 5 | 4 | +0.570 | −0.026 | 27.5% | 33 |

All four winners lost money on the new days. Look at seed 3. This time
sells looked bad, and only 3% of the checks looked as striking. You know
from the way you made the prices that sells are just as good as buys.

## What you still don’t know

This rule has no advantage even before fees. In a real market you’d also
need to know what you pay to trade and how long your orders take to arrive.
Other traders might change their prices when they see yours. Nobody in
the replay does. Missing trades or a clock that’s a little out can change
which orders appear to trade.

Passing all four checks doesn’t mean you’ll make money.
