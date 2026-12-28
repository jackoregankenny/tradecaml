[← everything in tradecaml](../../README.md#libraries)

# `still`: does it still work?

Your strategy made money in the backtest. Now it’s trading for real and it’s had a bad
week. Has something changed? How much worse might it be?

An ordinary 5% test gives you a 5% risk of a false alarm **at one planned look**.
Try again every day and you get many more chances to fool yourself. With `still` the
5% covers all your looks together. You can stop whenever you like.

[Install tradecaml](../../docs/building.md#install) and add `tradecaml.still` and
`stdlib_upstream_compatible` to `libraries` in your `dune` file. The second comes with
the compiler and turns the answers into ordinary numbers.

To see the gap and the first alarm on a chart, use
[`Still_view`](../web/README.md#is-it-still-working).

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
  assert (F.to_float low > -5.04 && F.to_float high < -2.99)
```

- **How long might it take?** Before trading, `wait` guessed 16 days to spot a loss
  of four ticks a day. Here the alarm came on day 15. Rows count from zero.
- **How unusual is that?** If nothing changed, at most 5 in 100 strategies would
  ever see `chance` fall to 0.05 or less. That’s a risk of a false alarm. It doesn’t
  give the odds that your strategy is broken. `chance` remembers the strongest
  evidence so far, so it won’t rise again after a recovery.
- **When did it start?** `change` guesses things got worse on the first live day.
  It always makes a guess, even when there’s little evidence. A better market can
  set off the alarm too. Neither answer tells you why.
- **How much?** By day 110, `gap` puts us about three to five ticks a day worse.
  It measures live minus backtest. Suppose the only change was a fixed amount
  added to each result from day one. In at least 95 out of 100 such runs, the
  interval should hold that amount every time you look. A wide interval, even
  one open to infinity, means it’s too early to say.

`expected` is the average day in the backtest. If the whole `gap` is below `-expected`,
your strategy is losing money. `length` counts the live days. For any one of them,
`result`, `chance_at` and `gap_at` give you the result and the answers you had that day.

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
hasn’t made £20 at this look. Round outwards. Between two amounts we use the
lower winnings for each side, so a gap can’t slip through between guesses.
If every amount is ruled out, we show the full spread of the observed differences.

The ideas come from Ville’s inequality (1939), Vovk’s conformal test martingales and Shafer and Vovk on testing by betting.

## Good to know

- **One result shouldn’t tell you about the next.** Nearby trades usually do.
  Add up a day, or longer if needed. Use the same length of time and the same
  units throughout. Use a backtest you didn’t pick for looking unusually good.
  The odds include the luck of that backtest and apply to one strategy.
- **Ties need a coin.** The proof assumes a fresh random order for equal results.
  To give the same answer every time, we use a fixed shuffle based on row numbers.
  With ties the stated odds are an approximation. Whole ticks avoid accidental
  differences from rounding.
- **A huge loss still counts as one bad day.** Ranks pick up changes in typical
  results. Watch the worst fall in [`profit`](../profit/README.md) too.
- **Small changes take a long time.** `wait` is a rough guide to how long it takes
  half the time. It tries the fall on the backtest itself and estimates how fast
  the best bet would grow. Live days gradually outnumber backtest days, making
  a difference harder to see. We subtract 3.7 divided by the backtest length from
  the average log growth per day to allow for that. We fitted 3.7 by comparing
  estimates with middle waiting times in simulated bell-shaped results, using
  250 to 2,000 backtest days and falls of 0.1 to 1 standard deviation. That’s a
  tenth to one times the usual size of the daily swings. `max_int` means you
  may never know: the fall is too small to see against a backtest that short.

## Speed

On an Apple M4 Pro, with 1,000 backtest days, running `scripts/bench.sh still_bench`:

| Operation | Average time | Longest single add | Words allocated per call |
|---|---:|---:|---:|
| Add the first 100 days | 7.42 µs | 798 µs | 16.87 |
| Add the first 1,000 | 4.23 µs | 320 µs | 27.30 |
| Add the first 10,000 | 4.13 µs | 330 µs | 21.62 |
| Add without growing storage | 3.95 µs | | 0 |
| `wait` | 40.83 µs | | 25 |

The first three rows include growing the history. We time individual calls on a
second pass. We keep 129 guesses between the two extremes once either end can be
pinned down. As the interval narrows, we space the guesses more closely and replay
the saved results. One add can then take as long as going through the whole history.
We wait for the history to at least double before doing this again, so in total
we replay at most two days’ worth of bets per day added.
