[← everything in tradecaml](../../README.md#libraries)

# `scale`: axes and number text

Where a price goes on the screen, which prices to write beside the chart, and how to write
them.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.scale` to
`libraries` in your `dune` file.

From [an example you can run](../../examples/bars_example.ml):

```ocaml
let ticks = Ticks.numeric ~lo:97. ~hi:103. ~count:4 in
assert (ticks.values = [| 98.; 100.; 102. |]);
assert (Text.number ~decimals:2 1234567.891 = "1,234,567.89");
assert (Text.compact 1_234_567. = "1.23M")
```

| Name | What it is |
|---|---|
| [`View`](view.mli) | What part of the data is showing, and the box it is drawn in. Turns a price into a place on the screen and back, and does dragging and zooming |
| [`Ticks`](ticks.mli) | Round numbers for an axis (1, 2, 5, 10…), and sensible times, days, months and years. Times are in UTC |
| [`Text`](text.mli) | Numbers as text. It leaves out OCaml’s `Printf`, which would make a web page bigger |
