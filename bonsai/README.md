# tradecaml.bonsai

Optional Bonsai component for the tradecaml chart. The core library, the web
widget and the 24 KB JS bundle never depend on Bonsai. This library is
`(optional)`, so builds without Bonsai skip it.

```ocaml
let component graph =
  let data, set_data = Bonsai.state (Tradecaml_bonsai.Data.of_series series) graph in
  let hovered, set_hovered = Bonsai.state None graph in
  Tradecaml_bonsai.component ~theme ~on_hover:set_hovered data
```

- `Data.t` is a snapshot (data + version). Series and bars are mutable and large,
  so to change the data you mutate them and publish `Data.of_series series` or
  `Data.of_bars bars`.
- `~style` sets the chart type for bars (candles, hollow, bars, Heikin-Ashi, line,
  area, baseline) and can change at any time.
  The chart redraws, recomputes only the LOD columns that changed, and keeps
  following the latest point if it was on screen.
- `on_hover` receives `Some index` under the crosshair and `None` when the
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

The example has a chart type switcher, a theme toggle, live data from a Bonsai clock, and a readout
that follows the crosshair. Its bundle is ~1.3 MB (410 KB gzip), almost all of
it Core and Bonsai.
