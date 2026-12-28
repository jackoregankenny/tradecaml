[← all libraries](../../README.md#libraries)

# `web` · `tradecaml-web`

The browser layer: canvases, WebGPU and input. js_of_ocaml only.

| Module | What it is |
|---|---|
| [`Chart`](chart.mli) | The public widget: data, styles, indicators, drawings, feeds and input. It keeps a source model and a displayed model, which hold bricks for price-only styles. |
| [`Spark`](spark.mli) | A minimal sparkline: a series through `Lod` into any rect of a canvas (a table cell), or as a widget of its own. The smallest widget on the plumbing below, and the pattern to copy. |
| [`Ladder_view`](ladder_view.mli) | Canvas depth ladder over [`Ui.Ladder`](../ui/ladder.mli), with optional cumulative and traded lots. |
| [`Hindsight_view`](hindsight_view.mli) | Time and price map of hypothetical fills and waits over [`Ui.Fill_map`](../ui/fill_map.mli). |
| [`Table_view`](table_view.mli) | Virtual Canvas table over [`Datatable`](../table/datatable.mli), for a watchlist or a following tape. |
| [`Palette_view`](palette_view.mli) | DOM combobox and listbox over [`Command`](../keys/command.mli), with fuzzy titles, shortcuts and argument completion. |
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

## Market widgets

Link `tradecaml-web` and open `Tradecaml_web`. Give each canvas a sized
parent. Mount a single palette, typically under the document body. See
[terminal.ml](../../demo/terminal.ml) and [terminal.html](../../demo/terminal.html)
in the `@demo` build. Use `?theme=light` or `?theme=dark`. The time readout
is the mean interval between animation frames, including missed frames.

- **Depth.** The view fits the row count to the surface. Keep updating the
  book, traded volume and own orders, then call `Ladder_view.changed`.
  Wheel to scroll, double-click price or press Home to centre. Arrows
  choose a row and side, Enter or a click on a wing reports the displayed
  low tick. Bids are left of price, asks right. The callback alone decides
  what to do with a click. No order is sent.
- **Table.** Call `Table_view.changed` after edits to the data, layout or
  selection. Click headers to sort, Shift-click to add a key, drag a
  divider to resize or a header to move within its pin group. Widths are
  multiples of 8 CSS px. Scroll horizontally with a trackpad or Shift-wheel.
  Left/right enter and traverse the header, Enter sorts, Alt-left/right
  resizes and Alt-Shift-left/right moves. Up/down, Home, End and Page keys
  select rows. Click a group or press Enter on it to toggle. The sticky
  totals line uses the model's aggregates. Vertical scrolling stops
  follow. Use `Table_view.set_follow` to resume, for either source order.
  Selection is whole-row, and pinning controls display order only.
- **Commands.** Cmd-K or Ctrl-K opens the palette. Type part of a title
  or a command line. Use arrows to choose, Tab to complete, Enter to
  execute and Escape to close. Attach a keymap to the registry to show
  active shortcuts. Dispatch those shortcuts in the host, as in the demo.
  A parse error keeps the palette open. Labels are inserted as text.

The canvases use a monospaced font for tabular figures and colours from
`Paint`. [Grid](../ui/grid.mli) gives drawing and picking the same rounded
boundaries. Each screen slot remembers its entry, version and decorations.
The ladder also watches the bar maximum. The table reads one window, treats
regrouped headers as new entries and compares formatted text for optional
300 ms flashes. A flash repaints on arrival and expiry, with no intermediate
canvas work. `cell_colour` should depend on the entry and paint, returning
a prepared JS colour. Renderers cache formatted labels, but changed
numbers, `Datatable.cell_text`, ellipsis candidates and JS string conversion
can allocate. Layout and view snapshots allocate per update. The table
renders schema values as text, including Bar, Spark and Custom columns.

[Node tests](../../test/web/recording.cjs) record the actual draw calls
and exercise input, palette semantics and teardown. No widget is exported
by the chart JavaScript API.

## Hindsight

[The demo](../../demo/hindsight.html) runs a seeded [Lob market](../../demo/hindsight_market.ml)
through Hindsight, preloading 30 simulated minutes in batches before
switching to live updates. Open the `@demo` build with `?theme=light`
for a white background. See [hindsight.ml](../../demo/hindsight.ml) for
the controls and the two time-weighted tables. Both use a two-minute
sample ending far enough back for 30 seconds of patience plus the full
horizon. The sample follows the simulation clock independently of zoom.

Mount `Hindsight_view.create ~parent map` and call `Hindsight_view.changed`
after appending events or changing the horizon. Each column samples one
placement time, each row a price tick. A mid at the horizon better than the
fill price tints the background green, a worse one red. Blue means filled with no mid at the horizon, as
yet or because a side was missing, and blank means no observed fill or no mid
at placement. Wait mode shades longer
waits more strongly on a log scale. These moves ignore fees, size and
market impact.

The view scales one ImageData pixel per sample without smoothing, then
draws the bid and ask, sampled at the same times. A narrow spike can
fall between columns. Hover to trace an order to its fill and the mid
thereafter. Click to pin, click again or Escape to release. This uses a
separate canvas, so moving the pointer costs no new raster. Wheel or
+/− zooms time, dragging or arrows pan, double-click or Home restores
the latest 30 minutes. Enter pins an order without a pointer, arrows then
move it, and a status element describes it for screen readers. Vertical panning disables automatic price fitting
until reset. The display caps the price window at 512 ticks.

## Slice

Create one [`Slice_view`](slice_view.mli) per table and mount each chart
in its own sized parent. Drag to filter the other charts, move the band
or either edge, and double-click to clear. Arrows inspect, Shift extends,
Enter selects one bar and Escape clears. Call `changed` after adding rows
or selecting from code. Use `set_on_select` to update your own figures.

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
