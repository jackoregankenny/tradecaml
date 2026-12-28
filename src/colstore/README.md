[← everything in tradecaml](../../README.md#libraries)

# `colstore`: long lists of numbers that keep growing

Everything else is built on this. It holds millions of numbers, adds more to either end
without copying the old ones, and finds the lowest and highest in any stretch almost at once.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.colstore` to
`libraries` in your `dune` file.

From [an example you can run](../../examples/bars_example.ml):

```ocaml
let prices = Series.create () in
for second = 0 to 999_999 do
  Series.append prices (Float.of_int second) (100. +. Float.sin (Float.of_int second /. 1000.))
done;
let range = Series.range () in
Series.minmax prices 400_000 500_000 range;
assert (range.lo < 99.001 && range.hi > 100.999)
```

| Name | What it is |
|---|---|
| [`Column`](column.mli) | A list of numbers, kept in blocks of 4,096. Adding to the front or back never moves what is there |
| [`Series`](series.mli) | Points with an x and a y, such as times and prices. It remembers recent changes, so that whatever draws it only redoes those |
| [`Pyramid`](pyramid.mli) | The lowest and highest of each block, then of each pair of blocks, and so on. This is why finding them in a million points takes a few steps |
| [`Grow`](grow.mli) | The one place that asks for more memory. The rest is checked never to |
| `Float_u` | Numbers passed around without making garbage for the memory cleaner |

Good to know:

- **`Column` doesn’t check that a position exists.** Reserve the space first, as its page
  says. `Series` does check, except in functions called `unsafe_`, which are for tight loops.
- **A place never changes.** A number keeps its position when older ones are added in front,
  so anything you worked out about it stays right.
