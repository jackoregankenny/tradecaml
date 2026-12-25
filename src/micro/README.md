# Microstructure studies

`Micro` works on [market data](../md/README.md) and
[float columns](../colstore/column.mli), without a chart or a clock of
its own. Times are nondecreasing Unix seconds and can repeat. Columns
have no length, so pass the number of populated rows, including any
history at the front. A length larger than the available data is unsafe.

The snippets come from [micro_example.ml](../../examples/micro_example.ml).
It opens `Colstore`, `Md` and `Micro`, reads `times` and `mids` from a
`Series` of length `n`, and treats a trade tape as the trader's fills.

## [Asof](asof.mli)

Find the last quote at or before a trade. A tie goes to the last row,
and a NaN query or a query before the first quote gives `-1`. Source
times must be ordered and cannot contain NaNs.

```ocaml
let cursor = Asof.create () in
let i = Asof.find cursor times ~n (Float_u.of_float 1.5) in
assert (i = 1 && Column.get mids i = 101.);
```

The cursor checks its previous index, doubles the search range on forward
jumps and uses binary search to finish or move backwards. Reuse it after
appends and prepends with the new length. Rebase any indices you kept
yourself after a prepend. For a whole sorted column, `Asof.join` walks
both inputs once and writes into an existing int array. Neither API
interpolates or sets a maximum quote age.

## [Sampler](sampler.mli)

Turn irregular events into one row per bucket. Here the mid is 100 for
the first second and 101 for the second. It then stays at 102 until
second 10, including all of bucket 3.

```ocaml
let s = Sampler.create ~width:2. () in
for i = 0 to n - 1 do
  Sampler.add s ~time:(Column.get times i) (Column.get mids i)
done;
assert (Sampler.mean s 0 = 100.5);
assert (Sampler.mean s 3 = 102.);
```

Each event integrates the previous value up to the event time, splitting
at bucket edges. `advance` does the same without changing the value.
The forming row exposes the last value, extrema and mean so far. A new
event counts towards extrema immediately. Its weight in the mean grows
only as time passes. NaN stops the integral and its clock until the next
value. Without any valid elapsed time the mean is NaN.

Edges are recomputed from the origin and bucket number, including at the
Unix epoch with subsecond widths. The estimate from division is checked
against the actual edges. A gap of more than `max_gap` intervening rows
(default 4096) leaves a jump in the time column. The next row still
inherits the previous value. Use a larger limit or advance in steps
when a dense grid matters. There is no late-event correction.

## [Markout](markout.mli)

Measure the signed move from each fill price to the as-of mid at a
horizon in seconds. A rise helps a buyer, a fall helps a seller. Supply
the trader's side. The example assumes the trader was the aggressor.

```ocaml
let horizons = [| 1.; 10. |] in
let m = Markout.create ~horizons in
for i = 0 to Trades.length trades - 1 do
  Markout.add m ~time:(Trades.time trades i) ~price:(Trades.price trades i)
    ~size:(Trades.size trades i) ~side:(Trades.side trades i)
done;
Markout.resolve m ~times ~mids ~n;
assert (Float_u.to_float (Markout.get m ~fill:2 ~horizon:1) = -2.);
assert (Float_u.to_float (Markout.mean m ~side:Buy ~horizon:0) = 0.5);
assert (Float_u.to_float (Markout.weighted_mean m ~side:Buy ~horizon:0) = 0.75);
```

Call `resolve` after adding fills or appending quotes. A result stays
NaN until the mid feed reaches or passes the target. If quotes jump
over it, use the last quote at or before the target. To signal an
outage, append a NaN mid. Missing mids and unknown sides give NaN and
are excluded from both means and counts.

Each horizon has an as-of cursor and a position in the fill tape.
Targets exactly at the latest quote time share a running subtotal,
so another quote at that time reprices the whole group in constant
time. Once the feed moves on, the group joins the permanent totals.
Reads are constant time. The study retains its fill history and one
result per fill and horizon. Rebuild after a prepend or correction.
