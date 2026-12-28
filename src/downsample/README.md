[← everything in tradecaml](../../README.md#libraries)

# `downsample`: a million points on a small screen

A screen is a few thousand dots wide. This turns a million points into the few thousand that
matter, and the picture looks the same.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.downsample` to
`libraries` in your `dune` file.

From [an example you can run](../../examples/bars_example.ml):

```ocaml
let view = { View.x0 = 0.; x1 = 999_999.; y0 = 0.; y1 = 1000. } in
let screen = { View.left = 0.; top = 0.; width = 800.; height = 400. } in
let line = Lod.out () in
Lod.compute points view screen line;
assert (Lod.visible line = 1_000_000 && Lod.length line < 3_300)
```

`points` is a [`Series`](../colstore/series.mli). `Lod.points line` is what to draw.

There is one module, [`Lod`](lod.mli). For each column of dots on the screen it keeps four
points: the first, the lowest, the highest and the last. So no spike is ever lost.

It also remembers its work. When you drag the chart it only works out the part that comes
into view, and when a price changes it only redoes the columns that price is in. The tests
move, zoom and edit at random, and check that the answer is the same as starting from
nothing.
