[← all libraries](../../README.md#libraries)

# `colstore` · `tradecaml.colstore`

Columnar storage: the bottom layer everything else is built on.

| Module | What it is |
|---|---|
| [`Column`](column.mli) | A chunked float column (4,096-value chunks). Growing at either end never copies, and a value's physical position never changes. |
| [`Series`](series.mli) | x/y line data on columns, with a ring of recent edits so caches can recompute only what changed. |
| [`Pyramid`](pyramid.mli) | Min/max summaries at power-of-two levels: O(log n) range extrema and O(log n) updates, pinned to physical positions. |
| [`Grow`](grow.mli) | The only buffer growth allowed in `[@zero_alloc]` code, as a few assumed slow paths. |
| `Float_u` | `float#` (unboxed floats), re-exported for the libraries above. |

## OxCaml here

- `[@zero_alloc]` on `Series.append`, `minmax` and the binary searches; `[@zero_alloc assume]` on the growth paths (`Grow`, `Column.extend`, `Pyramid.add_level`), so `grep "zero_alloc assume"` lists every exception.
- `float#` arguments (`Series.lower_bound : t -> float# -> …`), so floats cross non-inlined calls without boxing.
- `type t : mutable_data` in the interfaces: a kind annotation telling the checker an abstract type is never a float, so arrays of it need no float-array checks.

## Interview topics it exercises

Cache-friendly columnar layout; amortised growth without copying; range-min/max trees (a segment tree by another name); stable positions under prepends.
