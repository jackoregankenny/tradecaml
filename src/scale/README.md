[← all libraries](../../README.md#libraries)

# `scale` · `tradecaml.scale`

Mapping data to pixels and numbers to text.

| Module | What it is |
|---|---|
| [`View`](view.mli) | The viewport: data ranges, pixel rects, pan and zoom. |
| [`Ticks`](ticks.mli) | Nice numeric, log, calendar (UTC) and bar-index axis ticks. |
| [`Text`](text.mli) | Number formatting without Printf (`fixed`, `number`, `compact`), which keeps the JS bundle small. |

## OxCaml here

- `Ticks.nice_step` is `[@inline]`, so the hot paths that call it stay allocation-free.

## Interview topics it exercises

Tick generation (1-2-5 steps, calendar boundaries); formatting floats exactly without Printf.
