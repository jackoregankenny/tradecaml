[← all libraries](../../README.md#libraries)

# `web` · `tradecaml.web`

The browser layer: canvases, WebGPU and input. js_of_ocaml only.

| Module | What it is |
|---|---|
| [`Chart`](chart.mli) | The public widget: data, styles, indicators, drawings, feeds and input. It keeps a source model and a displayed model, which hold bricks for price-only styles. |
| [`Spark`](spark.mli) | A minimal sparkline: a series through `Lod` into one small canvas, no axes. The smallest widget on the plumbing below, and the pattern to copy. |
| [`Frame`](frame.mli) | On-demand `requestAnimationFrame`: one loop for the page, each widget queued at most once, with its dirty bits and drivers. |
| [`Surface`](surface.mli) | A widget's root element and stacked canvases, sized in device pixels, following resizes and the device pixel ratio. |
| [`Paint`](paint.mli) | The theme as ready JS values (colours, fonts, alignments), built once per theme or DPR change. |
| [`Pointer`](pointer.mli) | Pointer position and hover, flick inertia, wheel deltas and keydowns. The drags themselves stay with each widget. |
| [`Pane`](pane.mli) | A band of a plot with its own y scale, ticks and labels; stacking by weight, separators, grid. |
| [`Jsx`](jsx.mli) | A minimal FFI on js_of_ocaml runtime primitives. The `Js_of_ocaml` library isn't linked, which saves its Printf-heavy exception printers. |
| `Gpu` | WebGPU: instanced quads for rectangles, analytic capsule lines, a fragment-shader heatmap over a texture ring. One device and one set of pipelines per page; a context and buffers per canvas. |
| `C2d` | Canvas 2D: thin bindings, a text measure cache, and the Canvas 2D series renderer (lines, rects, bubbles, heatmap). |
| `Chart_paint` | The chart's colours beyond `Paint`: rectangle kinds, baseline and band fills, footprint tints, dashes. |
| `Footprint_view`, `Bricks_view` | Footprint bars, and Kagi and point & figure, drawn in Canvas 2D on the chart's background for both renderers. |

## OxCaml here

- OxCaml compiled to JavaScript: the unboxed and kind-annotated engine code runs unchanged under js_of_ocaml 6.3+ox.

## Interview topics it exercises

GPU instancing and shaders; layered redraw (background, series and overlay canvases); FFI design that keeps a bundle at 72 KB gzip.
