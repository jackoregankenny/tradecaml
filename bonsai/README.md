# tradecaml.bonsai

Optional Bonsai component for the tradecaml chart. The core library, the web
widget and the 72 KB (gzip) JS bundle never depend on Bonsai. This library is
`(optional)`, so builds without Bonsai skip it.

```ocaml
let component graph =
  let data, set_data = Bonsai.state (Tradecaml_bonsai.Data.of_bars bars) graph in
  let tool, set_tool = Bonsai.state None graph in
  let drawings, set_drawings = Bonsai.state [] ~equal:phys_equal graph in
  Tradecaml_bonsai.component ~theme
    ~indicators:(Bonsai.return [ Indicator.Sma 20; Rsi 14 ])
    ~tracks:(Bonsai.return [ fills; inventory ])
    ~tool ~on_tool:set_tool ~drawings ~on_drawings:set_drawings data
```

Everything is declared, and the chart applies only what changed:

- **Data.** `Data.t` is a snapshot (data + version). Series and bars are mutable and
  large, so to change the data you mutate them and publish `Data.of_series series`
  or `Data.of_bars bars`. `Data.of_feed feed ~symbol ~interval` takes bars from a
  feed instead (history paged in as you scroll, live trades). A new symbol or
  interval on the same feed switches in place.
- **`~style`** sets the chart type for bars and can change at any time.
- **`~indicators`** is a list of specs. Each update adds the new ones and removes
  the ones that have gone, and the rest keep their computed values. Built-in specs
  compare by value, so `[ Sma 20 ]` rebuilt every render is fine. Custom specs
  compare by identity.
- **`~tracks`** is a list of `Track.t` (fills, inventory, P&L), compared by
  identity, so create them once. After `Track.add` the chart redraws at the next
  update, for example a new data snapshot.
- **Drawing tools.** `~tool` arms a tool. The chart drops it after placing one and
  reports that through `~on_tool`, so keep the tool in state and pass its setter.
  `~on_drawings` receives the full list after every change: placing, dragging, or
  deleting with Del. Pass `~drawings` to set them, for example after restoring
  with `Drawing.of_string`. Passing back the list you were given doesn't reset
  anything. `~magnet` snaps to the open, high, low or close.
- **`on_hover`** receives `Some index` under the crosshair, and `None` when the
  pointer leaves the plot, as a Bonsai effect. Use it to link views.
- Theme, renderer and name changes are applied in place. The chart (and its
  GPU device) is created on mount and destroyed on unmount via
  `Vdom.Node.widget_of_module`.

## Toolchain

Bonsai v0.18 (preview) on the project's OxCaml switch. `bonsai_web` is
installed with the rest of the toolchain; see "Build and run" in the main
README, including the `ppx_css` pin.

## Build and run the example

```
bonsai/build.sh   # background priority, 2 jobs; JOBS=N to override
python3 -m http.server 8767 --directory _build/default/bonsai/example
```

The example executable only builds when `TRADECAML_BONSAI=1` is set (which
`bonsai/build.sh` does), so a plain `dune build` doesn't spend time on its bundle.

The example has:
- a data picker: generated bars, live from a Bonsai clock, or the synthetic feed's symbols
- a chart type switcher, a theme toggle and indicator toggles
- a drawing toolbar with magnet and clear, plus a drawing count
- tick-rule upticks and downticks and a cumulative volume delta, as tracks
- a readout that follows the crosshair

Its bundle is ~1.4 MB (448 KB gzip), almost all of it Core and Bonsai.
