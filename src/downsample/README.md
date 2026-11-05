[← all libraries](../../README.md#libraries)

# `downsample` · `tradecaml.downsample`

Level of detail: drawing a million points as a few thousand.

| Module | What it is |
|---|---|
| [`Lod`](lod.mli) | M4 reduction (first/min/max/last per pixel column) over power-of-two bins cached per zoom width, plus lines drawn one stroke per merged candle. |

## OxCaml here

- `compute`, `compute_grouped`, `stepped` and the bin builders are `[@zero_alloc]`. Growth goes through `Grow`, and the zoom level is passed as `float#`.
- The cached result is property-tested against a from-scratch build after random pans, zooms, resizes, appends and edits.

## Interview topics it exercises

Downsampling that's visually lossless; cache invalidation by data position, not view; binary search over sorted data.
