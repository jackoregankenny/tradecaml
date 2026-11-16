[← all libraries](../../README.md#libraries)

# `web` · `tradecaml.web`

The browser layer: canvases, WebGPU and input. js_of_ocaml only.

| Module | What it is |
|---|---|
| [`Chart`](chart.mli) | The public widget: data, styles, indicators, drawings, feeds and input. It keeps a source model and a displayed model, which hold bricks for price-only styles. |
| [`Spark`](spark.mli) | A minimal sparkline: a series through `Lod` into any rect of a canvas (a table cell), or as a widget of its own. The smallest widget on the plumbing below, and the pattern to copy. |
| [`Frame`](frame.mli) | On-demand `requestAnimationFrame`: one loop for the page, each widget queued at most once. It runs the widget's drivers and hands its draw the dirty bits. |
| [`Surface`](surface.mli) | A widget's root element and stacked canvases, sized in device pixels, following resizes and the device pixel ratio. |
| [`Paint`](paint.mli) | The theme as ready JS values (colours, fonts, alignments), built once per theme or DPR change. |
| [`Pointer`](pointer.mli) | Pointer position and hover, flick inertia, wheel deltas and keydowns. The drags themselves stay with each widget. |
| [`Pane`](pane.mli) | A band of a plot with its own y scale, ticks and labels; stacking by weight, separators, grid. |
| [`Canvas`](canvas.mli) | Canvas 2D for widgets: thin bindings, clipped polylines and areas, a text-width cache. |
| [`Jsx`](jsx.mli) | A minimal FFI on js_of_ocaml runtime primitives. The `Js_of_ocaml` library isn't linked, which saves its Printf-heavy exception printers. |
| `Gpu` | WebGPU: instanced quads for rectangles, analytic capsule lines, a fragment-shader heatmap over a texture ring. One device and one set of pipelines per page; a context and buffers per canvas. A lost device is requested again. |
| `C2d` | The chart's Canvas 2D series renderer, drawing what `Gpu` draws: lines, rectangle batches, bubbles, heatmap. |
| `Chart_paint` | The chart's colours beyond `Paint`: rectangle kinds, baseline and band fills, footprint tints, dashes. |
| `Footprint_view`, `Bricks_view` | Footprint bars, and Kagi and point & figure, drawn in Canvas 2D on the chart's background for both renderers. |

## A widget's lifecycle

[`spark.ml`](spark.ml) does each step in a few lines; [`chart.ml`](chart.ml) does the same with three layers.

1. **Create.** `Surface.create ~parent n` for the root and `n` canvases, a
   `Canvas.get` context per layer, `Frame.create` with `Frame.set_draw`,
   and `Paint.make`. Register `Surface.on_resize` with the widget's
   `layout`, and call `layout` once.
2. **Layout.** `Surface.layout` sizes every layer to the root in device
   pixels; when it returns `true` the pixel ratio changed, so rebuild
   `Paint` (fonts and dashes are scaled by it). Then invalidate every
   layer.
3. **Change.** Anything that changes what is shown calls
   `Frame.invalidate` with the bits of the layers it touches (or
   `Frame.mark` several, then one `Frame.request`). Nothing draws outside
   a frame.
4. **Draw.** `draw ts dirty` repaints the layers whose bit is set, across
   `Surface.px_width` by `px_height`. Frame has already run the drivers
   (`Frame.add_driver`, for scripted animation) and cleared the bits.
   Return `true` only while the widget animates by itself, as with
   inertia after a flick.
5. **Destroy.** The widget cancels its own frames: `Frame.cancel` drops a
   queued frame, its drivers and later requests. Then free GPU resources
   and anything still on its way (the chart's WebGPU device may arrive
   after destroy), and `Surface.destroy` disconnects the observer and
   takes the root off the page.

## OxCaml here

- OxCaml compiled to JavaScript: the unboxed and kind-annotated engine code runs unchanged under js_of_ocaml 6.3+ox.

## Interview topics it exercises

GPU instancing and shaders; layered redraw (background, series and overlay canvases); FFI design that keeps a bundle at 72 KB gzip.
