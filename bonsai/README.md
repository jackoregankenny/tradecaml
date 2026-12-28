[← everything in tradecaml](../README.md#libraries)

# `tradecaml-bonsai`: put a chart on a Bonsai page

Use this if you build web pages with Bonsai, Jane Street’s library for OCaml.
Give the chart your data and settings. It fills its box and applies only what changed.

[Install tradecaml with Bonsai](../docs/building.md#with-bonsai) and add `tradecaml-bonsai`
to `libraries` in your `dune` file. Use Bonsai v0.18 preview and `bonsai_web` with the
project’s OxCaml compiler and the patched `ppx_css`.

Here `bars` holds the prices, `fills` your trades and `inventory` how much you hold.
See [the full example](example/main.ml) for a page with controls.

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

| Name | What it does |
|---|---|
| [`Tradecaml_bonsai`](src/tradecaml_bonsai.mli) | Makes the chart and connects it to your page |
| [`Data`](src/tradecaml_bonsai.mli) | Pairs your data with its version so the chart knows when to redraw |

## Change the data

Change your points or bars in place. Then publish `Data.of_series series` for a line or
`Data.of_bars bars` for bars. For live trades and older bars as you scroll, use
`Data.of_feed feed ~symbol ~interval`. You can switch stock or time interval on the same
feed without making a new chart.

| Setting | What to give it |
|---|---|
| `~style` | The [kind of chart](../docs/chart-types.md) to draw from bars |
| `~indicators` | Calculations to show, such as a moving average. The chart keeps results for those still on the list |
| `~tracks` | Lists of trades, holdings or profit and loss. After `Track.add` the change appears on the next update, such as a new data version |
| `~on_hover` | A Bonsai effect to link views. It gets `Some index` under the crosshair and `None` when the pointer leaves |

A line ignores style, indicators and tracks. For bars you can rebuild a list like
`[ Sma 20 ]` every time. **Make custom indicators and tracks once.** The chart checks
whether they’re the same objects. For built-in indicators it compares the settings.

## Keep drawings on the page

Choose a tool with `~tool`. After one drawing the chart drops the tool and calls
`~on_tool`. Keep the tool in state and pass its setter. `~magnet` snaps to a bar’s
first, highest, lowest or last price.

`~on_drawings` gives you the whole list after each new drawing, drag or deletion with Del.
Pass it back through `~drawings` without resetting anything, or restore a saved list with
`Drawing.of_string`.

You can change the name, theme and drawing method in place. `Vdom.Node.widget_of_module`
creates the chart and its graphics device when it appears and frees both when it goes.

## Run the example

```
bonsai/build.sh   # background priority, 2 jobs; JOBS=N to override
python3 -m http.server 8767 --directory _build/default/bonsai/example
```

The script sets `TRADECAML_BONSAI=1`. Ordinary builds skip the example. Try made-up bars,
live updates from a Bonsai clock or different symbols from a simulated feed. Switch
charts, themes and indicators. Try snapping, counting and clearing drawings, and follow
the crosshair readout. The extra tracks show trades classified by price direction and
the running difference between buying and selling volume.

The example takes about 1.4 MB (448 KB with gzip), mostly Core and Bonsai. The main
library, the web chart and the separate JavaScript file (75 KB with gzip) don’t need Bonsai.
