(* A Bonsai app driving the tradecaml chart: theme toggle, live data from a
   Bonsai clock, and the crosshair position flowing back as Bonsai state. *)

open! Core
open! Bonsai_web
open Bonsai.Let_syntax
open Tradecaml

let series =
  let xs, ys = Gen.walk 1_000_000 in
  Series.of_arrays xs ys

let rng = Gen.rng 7l

(* Mutates the shared series, then returns a fresh snapshot for Bonsai. *)
let tick () =
  let y = Gen.tick rng ~last:(Series.last_y series) ~vol:0.0006 in
  Series.append series (Series.last_x series +. 60.) y;
  Tradecaml_bonsai.Data.of_series series

let button ~label ~on_click =
  Vdom.Node.button
    ~attrs:[ Vdom.Attr.on_click (fun _ -> on_click); Vdom.Attr.class_ "btn" ]
    [ Vdom.Node.text label ]

let readout data hovered =
  let s = Tradecaml_bonsai.Data.series data in
  let i = match hovered with Some i -> i | None -> Series.length s - 1 in
  let label = match hovered with Some _ -> "crosshair" | None -> "last" in
  Vdom.Node.span
    ~attrs:[ Vdom.Attr.class_ "readout" ]
    [ Vdom.Node.text
        (label ^ "  " ^ Ticks.format_time ~with_time:true (Series.x s i) ^ "  "
        ^ Ticks.format_number ~decimals:2 (Series.y s i)
        ^ "  ·  " ^ Ticks.format_number ~decimals:0 (Float.of_int (Series.length s)) ^ " pts")
    ]

let component (local_ graph) =
  let data, set_data =
    Bonsai.state (Tradecaml_bonsai.Data.of_series series) ~equal:Tradecaml_bonsai.Data.equal graph
  in
  let dark, set_dark = Bonsai.state true graph in
  let live, set_live = Bonsai.state false graph in
  let hovered, set_hovered = Bonsai.state None ~equal:[%equal: int option] graph in
  let () =
    let effect =
      let%arr live = live and set_data = set_data in
      if live then Effect.bind (Effect.of_thunk tick) ~f:set_data else Effect.Ignore
    in
    Bonsai.Clock.every ~when_to_start_next_effect:`Every_multiple_of_period_non_blocking
      (Bonsai.return (Time_ns.Span.of_int_ms 50)) effect graph
  in
  let theme =
    let%arr dark = dark in
    if dark then Theme.dark else Theme.light
  in
  let chart =
    Tradecaml_bonsai.component ~theme ~name:(Bonsai.return "SIM · 1m")
      ~on_hover:(Bonsai.map set_hovered ~f:Fn.id) data
  in
  let%arr chart = chart and data = data and dark = dark and set_dark = set_dark
  and live = live and set_live = set_live and hovered = hovered in
  Vdom.Node.div
    ~attrs:[ Vdom.Attr.class_ "page"; Vdom.Attr.create "data-theme" (if dark then "dark" else "light") ]
    [ Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "bar" ]
        [ Vdom.Node.span ~attrs:[ Vdom.Attr.class_ "brand" ] [ Vdom.Node.text "tradecaml × Bonsai" ];
          button ~label:(if dark then "Light" else "Dark") ~on_click:(set_dark (not dark));
          button ~label:(if live then "Stop live" else "Live") ~on_click:(set_live (not live));
          readout data hovered ];
      Vdom.Node.div ~attrs:[ Vdom.Attr.class_ "chart" ] [ chart ] ]

let () = Bonsai_web.Start.start component
