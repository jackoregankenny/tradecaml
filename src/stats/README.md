[← all libraries](../../README.md#libraries)

# `stats` · `tradecaml.stats`

Link `tradecaml.stats` and use `Stats.Latency`, `Stats.Ewm` and
`Stats.Realised`. The chart engine's `Engine.Stats` still holds a ring
of recent samples. This library keeps no sample history of its own.

## Measuring a tail

A probe that waits for a response before sending the next request can
miss most of a stall. In this [example](../../examples/stats_example.ml)
a 1 s stall affects just one of 101 measured requests. Someone expecting
a probe every 10 ms also cares about the 99 requests never sent.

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

[Latency](latency.mli) divides each doubling of the value into
`2^bits` equal buckets, following [HdrHistogram](https://hdrhistogram.github.io/HdrHistogram/).
The leading bit selects the width. The next bits select the counter.
Quantiles report the upper edge, so they never understate a tail, with at
most `2^-bits` relative error.
Above the configured limit they report `Overflow`. The total count
includes those values and cannot exceed 2,147,483,647 in the browser.
Merge histograms of the same shape to combine shards, or clear between
reporting periods. There is no automatic expiry. Omission correction
assumes a fixed probing interval and costs one record per implied wait.

## Streaming moments

[Ewm](ewm.mli) decays the previous weight and combines its population
moments with one new sample. Supply observation indices or seconds and
measure the half-life in the same units. At equal times each sample
gets the same weight. A non-finite value drops the whole pair.
The variance has no small-sample bias correction.

## Annualised volatility

[Realised](realised.mli) reads reserved float columns. Pass the first
changed index as `from` and the exclusive end as `n`. The kernels warm
up from at most p earlier bars, then slide a range sum or update
centred moments as returns enter and leave. A missing or invalid price
breaks the run until the window fills again.

| Kernel | Inputs over p periods | First possible output |
|---|---|---|
| Close-to-close | p log returns | first + p |
| Parkinson | High and low | first + p − 1 |
| Garman–Klass | OHLC | first + p − 1 |
| Yang–Zhang | OHLC and prior close | first + p |

Close-to-close and Yang–Zhang need at least two periods. Only Yang–Zhang
separates overnight gaps. The caller supplies periods per year and is
responsible for session boundaries, splits and the sampling calendar.
See the interface for formulas and references.

Run the model comparisons, JavaScript checks and example with
`scripts/build.sh @test/stats/runtest @test/stats/js/js @examples/runtest`.
Run the native benchmark with `scripts/bench.sh stats_bench`.
