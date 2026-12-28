[← everything in tradecaml](../../README.md#libraries)

# `still`: does it still work?

Your strategy made money in the backtest. Now it’s trading for real and it’s had a bad
week. Has something changed? How much worse might it be?

An ordinary 5% test gives you a 5% risk of a false alarm **at one planned look**.
Try again every day and you get many more chances to fool yourself. With `still` the
5% covers all your looks together. You can stop whenever you like.

<picture>
  <source media="(prefers-color-scheme: light)" srcset="../../docs/img/still-light.png">
  <img src="../../docs/img/still-dark.png" alt="Made-up daily results against a backtest. The strategy lost its edge on day 101, and the range of possible gaps drifts below zero. The alarm came on day 144" width="100%">
</picture>

[Try it](https://jackoregankenny.github.io/tradecaml/still.html). Choose what goes wrong and when, and
see how long it takes to show. [`Still_view`](../web/README.md#is-it-still-working) draws
the chart.

[Install tradecaml](../../docs/building.md#install) and add `tradecaml.still` and
`stdlib_upstream_compatible` to `libraries` in your `dune` file. The second comes with
the compiler and turns the answers into ordinary numbers.

## Four ticks worse

Here’s [an example you can run](../../examples/still_example.ml). We’ve made up two
short repeating patterns so you can see exactly what changed. The 275 days in the
backtest earned a tick a day on average. The next 110 lost three a day.

```ocaml
module F = Stdlib_upstream_compatible.Float_u

let () =
  (* Daily profit in ticks. The backtest made one tick a day on average. *)
  let backtest = Float.Array.init 275 (fun i -> float (i mod 11 - 4)) in
  let t = Still.create backtest in
  assert (Still.wait t ~worse:4. = 16);
  for i = 0 to 109 do
    Still.add t (float (i mod 11 - 8))
  done;
  let #{ low; high } : Still.gap = Still.gap t in
  assert (F.to_float (Still.chance_at t 13) > 0.05);
  assert (F.to_float (Still.chance_at t 14) <= 0.05);
  let #{ from; worse } : Still.change = Still.change t in
  assert (from = 0 && worse);
  assert (F.to_float low <= -4. && F.to_float high >= -4.);
  assert (F.to_float low > -5.2 && F.to_float high < -2.9)
```

- **How long might it take?** Before trading, `wait` guessed 16 days to spot a loss
  of four ticks a day. Here the alarm came on day 15. Rows count from zero.
- **How unusual is that?** A strategy that hasn’t changed has at most a 1 in 20 chance
  of ever seeing `chance` fall to 0.05. That’s the risk of a false alarm. It doesn’t
  give the odds that your strategy is broken. `chance` remembers the strongest
  evidence so far, so it won’t rise again after a recovery.
- **When did it start?** `change` goes with that strongest evidence. It guesses things
  got worse on the first live day. It always makes a guess, even when there’s little
  to go on. A better market can set off the alarm too. Neither answer tells you why.
- **How much?** By day 110, `gap` puts us about three to five ticks a day worse.
  It measures live minus backtest. Suppose the only change was a fixed amount
  added to each result from day one. In at least 95 out of 100 such runs, the
  interval should hold that amount every time you look. A wide interval, even
  one open to infinity, means it’s too early to say. Now and then no fixed amount
  fits at all, say if results climb every single day. Then both ends are `nan`.

`length` counts the live days. For any one of them, `result`, `chance_at` and `gap_at`
give you the result and the answers you had that day. `expected` is the average day in
the backtest. None of this says whether you’re making money. For that, add up the
live results, or use [`profit`](../profit/README.md).

## What makes the daily check fair?

Put today’s profit in order among all the days so far, including the backtest.
If every ordering of those days is equally likely, today’s place is equally likely
to be anywhere. Yesterday’s place gives you no head start in guessing it.

Imagine sharing a pound among 16 bets. Half favour good days and half bad ones,
at different stakes. Hold back half the pound and put a little more to work each
day, so a change can still show up after a long good spell. Count the cash left over
too. With fair bets the chance of **ever** turning £1 into £20 is at most 1 in 20.
So `chance` is one divided by the most money we’ve ever had.

To measure the gap, try taking different amounts off every live result and bet
again, this time with the whole pound from day one. Keep every amount that
hasn’t made £20 at this look. We try 129 amounts, and rule out the ones between two
guesses only when every one of them must have made £20.

The ideas come from Ville’s inequality (1939), Vovk’s conformal test martingales and
Shafer and Vovk on testing by betting.

## Good to know

- **One result shouldn’t tell you about the next.** Nearby trades usually do.
  Add up a day, or longer if needed. Use the same length of time and the same
  units throughout. Use a backtest you didn’t pick for looking unusually good.
  The odds include the luck of that backtest and apply to one strategy.
- **Equal days share a place.** Many strategies do nothing on most days. Those days
  sit together in the middle of their places, so they say next to nothing. But the
  proof needs every result to differ. For equal ones we only have simulations. We
  tried 45 mixes, from coin flips to strategies that trade one day in 50, with 400
  runs of 600 days each. False alarms came in 0 to 2.3% of them.
- **A huge loss still counts as one bad day.** Ranks pick up changes in typical
  results. Watch the worst fall in [`profit`](../profit/README.md) too.
- **Small changes take a long time.** `wait` is a rough guide to how long it takes
  half the time. It tries the fall on the backtest itself and works out how fast the
  best bet would grow. As live days pile up, each new one is compared mostly with
  other live days, and they’ve changed too. So a small change can hide for good if
  the backtest is short. To allow for that we take 3.7 divided by the backtest length
  off the growth per day, a number we fitted to simulations. We tried falls of four
  sizes on 20 to 5,000 backtest days, with results that were bell-shaped, lopsided,
  prone to extremes or in whole ticks. In 68 of those mixes the real wait was 500 days
  or less, and the guess came within a third of it 64 times. Longer waits are much
  harder to guess. `max_int` means we can’t give you a number.

To check the simulations yourself, run `scripts/build.sh test/still/simulation.exe`, then
`_build/default/test/still/simulation.exe full`. It takes about half a minute.

## Speed

On an Apple M4 Pro laptop that was busy with other work, so expect better. There were
1,000 backtest days, and we ran `scripts/bench.sh still_bench`:

| Operation | Average time | Longest single add | Words allocated per call |
|---|---:|---:|---:|
| Add the first 100 days | 14.8 µs | 0.6 ms | 16.87 |
| Add the first 1,000 | 10.4 µs | 2.8 ms | 27.30 |
| Add the first 10,000 | 7.5 µs | 2.8 ms | 21.62 |
| Add without growing storage | 7.0 µs | | 0 |
| `wait` | 55 µs | | 25 |

The first three rows include growing the history. We time individual calls on a
second pass. We keep 129 guesses at the gap, close together around the answer and
further apart outside it. As the answer narrows, we move them closer and replay the
saved results. One add can then take as long as going through the whole history, up
to three times over. In all, we replay at most three days’ worth of bets per day added.
