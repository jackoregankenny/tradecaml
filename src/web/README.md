[← all libraries](../../README.md#libraries)

# `web` · `tradecaml.web`

The browser layer: canvases, WebGPU and input. js_of_ocaml only.

| Module | What it is |
|---|---|
| [`Chart`](chart.mli) | The public widget: data, styles, indicators, drawings, feeds and input. It keeps a source model and a displayed model, which hold bricks for price-only styles. |
| [`Jsx`](jsx.mli) | A minimal FFI on js_of_ocaml runtime primitives. The `Js_of_ocaml` library isn't linked, which saves its Printf-heavy exception printers. |
| `Gpu` | WebGPU: instanced quads for rectangles, analytic capsule lines, a fragment-shader heatmap over a texture ring. |
| `C2d` | Canvas 2D fallback, with cached colour and font strings. |

## OxCaml here

- OxCaml compiled to JavaScript: the unboxed and kind-annotated engine code runs unchanged under js_of_ocaml 6.3+ox.

## Interview topics it exercises

GPU instancing and shaders; layered redraw (background, series and overlay canvases); FFI design that keeps a bundle at 72 KB gzip.
