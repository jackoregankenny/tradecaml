[← everything in tradecaml](../../README.md#libraries)

# `stats`: measure delays and price swings

Find out how long the slowest requests took, give recent readings more weight, or measure
how much a price moves. You don’t have to keep every reading.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.stats` to
`libraries` in your `dune` file.

In [this example](../../examples/stats_example.ml) you plan to send a request every 10 ms
but wait for each reply before sending another. One of 101 requests takes a whole second.
While you wait, you miss 99 requests you planned to send.

```ocaml
open Stats

(* A probe runs every 10 ms until a single 1000 ms stall. *)
let () =
  let raw = Latency.create ~bits:10 ~limit:10_000 in
  let corrected = Latency.create ~bits:10 ~limit:10_000 in
  let probe ms =
    Latency.record raw ms;
    Latency.record_corrected corrected ~interval:10 ms
  in
  for _ = 1 to 100 do probe 1 done;
  probe 1000;
  assert (Latency.quantile raw 0.99 = Value 1);
  assert (Latency.quantile corrected 0.99 = Value 980)
```

The first result says 99% took at most 1 ms. Count the waits those missing requests
would have had and that rises to 980 ms.

| Name | What it does |
|---|---|
| [`Latency`](latency.mli) | Counts delays in ranges and finds the wait below which a given share of requests finish |
| [`Ewm`](ewm.mli) | Tracks averages, spread and how two sets of readings move together, giving newer ones more weight |
| [`Realised`](realised.mli) | Estimates a year’s worth of price swings from a run of price bars |

These keep no sample history. The chart’s `Engine.Frame_stats` keeps recent samples separately.

## Count the long waits

Use `record_corrected` only for requests due at a fixed interval. It records each implied
wait separately. For ordinary readings use `record`. Nothing expires. Clear the counts
between reports, or merge counts with the same settings from several workers.

Like [HdrHistogram](https://hdrhistogram.github.io/HdrHistogram/), `Latency` divides each
doubling of the delay into 2 raised to `bits` equal ranges. A quantile, such as the 99%
cut-off above, gives the top of its range, or the largest reading if that’s smaller. It
never rounds down. The relative error is at
most one divided by the number of ranges per doubling.

Above `limit` you get `Overflow`. Those readings still count towards the total, which
can’t exceed 2,147,483,647 in the browser.

## Give recent readings more weight

Choose a half-life, the time it takes a reading to lose half its weight. Use seconds or
reading numbers for both the clock and the half-life. Readings at the same time count
equally. If either value is infinite or isn’t a number, `Ewm` skips the pair. It makes
no adjustment to the variance (spread around the average) for small samples.

## Measure price swings

Reserve space in the number columns first. Set `from` to the first changed bar and `n`
to one past the last. For a window of `p` periods, `Realised` looks back at most `p` bars,
then updates the sums as each bar enters and leaves. A missing or invalid price means
you must wait for another full window.

| Method | What it uses | First possible result |
|---|---|---|
| Close-to-close | `p` changes between closing prices, measured as the log of their ratio | `first + p` |
| Parkinson | Highest and lowest prices | `first + p − 1` |
| Garman–Klass | Opening, highest, lowest and closing prices | `first + p − 1` |
| Yang–Zhang | Those four prices and the previous close | `first + p` |

Close-to-close and Yang–Zhang need at least two periods. Only Yang–Zhang measures
overnight jumps separately. Supply the number of periods per year. You handle trading
hours, stock splits and which dates to sample. [Formulas and sources](realised.mli).

## Tests and speed

Run `scripts/build.sh @test/stats/runtest @test/stats/js/js @examples/runtest` to
compare against simpler calculations, check JavaScript and run the example.
Time the native version with `scripts/bench.sh stats_bench`.
