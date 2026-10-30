(* A Bonsai app driving the tradecaml chart: chart type switcher, theme toggle,
   live data from a Bonsai clock, and the crosshair position flowing back as Bonsai state. *)

open! Core
open! Bonsai_web
open Bonsai.Let_syntax
open Tradecaml

let bars = Gen.bars 200_000
let rng = Gen.rng 7l

(* Mutates the shared bars, then returns a fresh snapshot for Bonsai: trades
   in the forming bar, and a new bar every so often. *)
let tick () =
  let p = Bars.last_close bars in
  let q = Gen.tick rng ~last:p ~vol:0.0006 in
  if Float.(Gen.next rng < 0.05) then
    Bars.append bars ~time:(Bars.last_time bars +. 60.) ~open_:p ~high:(Float.max p q)
      ~low:(Float.min p q) ~close:q ~volume:10.
  else Bars.tick bars ~price:q ~volume:10.;
  Tradecaml_bonsai.Data.of_bars bars

let button ~label ~on_click =
  Vdom.Node.button
    ~attrs:[ Vdom.Attr.on_click (fun _ -> on_click); Vdom.Attr.class_ "btn" ]
    [ Vdom.Node.text label ]

let style_select ~current ~on_change =
  Vdom.Node.select
    ~attrs:
      [ Vdom.Attr.class_ "btn";
        Vdom.Attr.title "Chart type";
        Vdom.Attr.on_change (fun _ name ->
            match Style.of_name name with Some s -> on_change s | None -> Effect.Ignore) ]
    (List.map Style.all ~f:(fun s ->
         Vdom.Node.option
           ~attrs:
             ([ Vdom.Attr.value (Style.name s) ]
             @ if phys_equal s current then [ Vdom.Attr.selected ] else [])
           [ Vdom.Node.text (Style.label s) ]))

let readout hovered =
  let i = match hovered with Some i -> i | None -> Bars.length bars - 1 in
  let label = match hovered with Some _ -> "crosshair" | None -> "last" in
  Vdom.Node.span
    ~attrs:[ Vdom.Attr.class_ "readout" ]
    [ Vdom.Node.text
        (label ^ "  " ^ Ticks.format_time ~with_time:true (Bars.time bars i) ^ "  "
        ^ Ticks.format_number ~decimals:2 (Bars.close bars i)
        ^ "  ·  " ^ Ticks.format_number ~decimals:0 (Float.of_int (Bars.length bars)) ^ " bars")
    ]

let component (local_ graph) =
  let data, set_data =
    Bonsai.state (Tradecaml_bonsai.Data.of_bars bars) ~equal:Tradecaml_bonsai.Data.equal graph
  in
  let style, set_style = Bonsai.state Style.Candles ~equal:phys_equal graph in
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
    Tradecaml_bonsai.component ~style ~theme ~name:(Bonsai.return "SIM · 1m")
      ~on_hover:(Bonsai.map set_hovered ~f:Fn.id) data
  in
  let%arr chart = chart and style = style and set_style = set_style and dark = dark and set_dark = set_dark
  and live = live and set_live = set_live and hovered = hovered in
  Vdom.Node.div
    ~attrs:[ Vdom.Attr.class_ "page"; Vdom.Attr.create "data-theme" (if dark then "dark" else "light") ]
    [ Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "bar" ]
        [ Vdom.Node.span ~attrs:[ Vdom.Attr.class_ "brand" ] [ Vdom.Node.text "tradecaml × Bonsai" ];
          style_select ~current:style ~on_change:set_style;
          button ~label:(if dark then "Light" else "Dark") ~on_click:(set_dark (not dark));
          button ~label:(if live then "Stop live" else "Live") ~on_click:(set_live (not live));
          readout hovered ];
      Vdom.Node.div ~attrs:[ Vdom.Attr.class_ "chart" ] [ chart ] ]

let () = Bonsai_web.Start.start component
