(* A Bonsai app driving the tradecaml chart: chart type, indicators, drawing
   tools, a feed or live generated data, tracks, and the crosshair position
   flowing back as Bonsai state. *)

open! Core
open! Bonsai_web
open Bonsai.Let_syntax
open Tradecaml

let bars = Gen.bars 200_000
let rng = Gen.rng 7l

(* Tracks over the live trades: each classified by the tick rule (above
   the last price is a buy, below a sell), and the running buy minus sell
   volume (cumulative volume delta). Built once: tracks compare by
   identity. *)
let buys = Track.create ~name:"Upticks" ~overlay:true Track.Buys
let sells = Track.create ~name:"Downticks" ~overlay:true Track.Sells
let cvd = Track.create ~name:"CVD" ~overlay:false Track.Line
let delta = ref 0.

module Jsx = Tradecaml_web.Jsx

(* Time of the last trade, kept inside the forming bar. *)
let clock = ref (Bars.last_time bars)

(* Mutates the shared bars and tracks, then returns a fresh snapshot for
   Bonsai: a trade in the forming bar, and a new bar every so often. *)
let tick () =
  let p = Bars.last_close bars in
  let q = Gen.tick rng ~last:p ~vol:0.0006 in
  if Float.(Gen.next rng < 0.05) then begin
    Bars.append bars ~time:(Bars.last_time bars +. 60.) ~open_:p ~high:(Float.max p q)
      ~low:(Float.min p q) ~close:q ~volume:10.;
    clock := Bars.last_time bars
  end
  else begin
    Bars.tick bars ~price:q ~volume:10.;
    clock := Float.min (Bars.last_time bars +. 59.) (!clock +. 0.5 +. Gen.next rng)
  end;
  if Float.(q > p) then (Track.add buys ~time:!clock q; delta := !delta +. 10.)
  else if Float.(q < p) then (Track.add sells ~time:!clock q; delta := !delta -. 10.);
  Track.add cvd ~time:!clock !delta;
  Tradecaml_bonsai.Data.of_bars bars

let feed =
  Feed.synthetic
    ~now:(Jsx.to_float (Jsx.call (Jsx.get Jsx.global "Date") "now" [||]) /. 1000.)
    ~defer:(fun k -> ignore (Jsx.call Jsx.window "setTimeout" [| Jsx.fn0 k; Jsx.int 120 |]))
    ~every:(fun sec f ->
      let id = Jsx.call Jsx.window "setInterval" [| Jsx.fn0 f; Jsx.int (Float.to_int (sec *. 1000.)) |] in
      fun () -> ignore (Jsx.call Jsx.window "clearInterval" [| id |]))
    Feed.samples

let indicator_choices =
  [ ("SMA 20", Indicator.Sma 20); ("EMA 50", Ema 50); ("VWAP", Vwap); ("RSI 14", Rsi 14);
    ("MACD", Macd (12, 26, 9)) ]

let tool_equal = Option.equal phys_equal

let tools =
  [ ("Trend", Drawing.Trend); ("Ray", Ray); ("H line", Hline); ("V line", Vline); ("Rect", Rect);
    ("Fib", Fib) ]

let button ?(on = false) ~label ~on_click () =
  Vdom.Node.button
    ~attrs:[ Vdom.Attr.on_click (fun _ -> on_click); Vdom.Attr.classes ([ "btn" ] @ if on then [ "on" ] else []) ]
    [ Vdom.Node.text label ]

let select ~title ~options ~current ~on_change =
  Vdom.Node.select
    ~attrs:[ Vdom.Attr.class_ "btn"; Vdom.Attr.title title; Vdom.Attr.on_change (fun _ v -> on_change v) ]
    (List.map options ~f:(fun (value, label) ->
         Vdom.Node.option
           ~attrs:([ Vdom.Attr.value value ] @ if String.equal value current then [ Vdom.Attr.selected ] else [])
           [ Vdom.Node.text label ]))

let readout hovered =
  let i = match hovered with Some i -> i | None -> Bars.length bars - 1 in
  let label = match hovered with Some _ -> "crosshair" | None -> "last" in
  Vdom.Node.span
    ~attrs:[ Vdom.Attr.class_ "readout" ]
    [ Vdom.Node.text
        (label ^ "  " ^ Ticks.format_time ~with_time:true (Bars.time bars i) ^ "  "
        ^ Ticks.format_number ~decimals:2 (Bars.close bars i))
    ]

let component (local_ graph) =
  let data, set_data =
    Bonsai.state (Tradecaml_bonsai.Data.of_bars bars) ~equal:Tradecaml_bonsai.Data.equal graph
  in
  let source, set_source = Bonsai.state "SIM" graph in
  let style, set_style = Bonsai.state Style.Candles ~equal:phys_equal graph in
  let shown, set_shown = Bonsai.state [ "SMA 20" ] graph in
  let tool, set_tool = Bonsai.state None ~equal:tool_equal graph in
  let magnet, set_magnet = Bonsai.state false graph in
  let drawings, set_drawings = Bonsai.state [] ~equal:phys_equal graph in
  let dark, set_dark = Bonsai.state true graph in
  let live, set_live = Bonsai.state false graph in
  let hovered, set_hovered = Bonsai.state None ~equal:[%equal: int option] graph in
  let () =
    let effect =
      let%arr live = live and set_data = set_data and source = source in
      if live && String.equal source "SIM" then Effect.bind (Effect.of_thunk tick) ~f:set_data
      else Effect.Ignore
    in
    Bonsai.Clock.every ~when_to_start_next_effect:`Every_multiple_of_period_non_blocking
      (Bonsai.return (Time_ns.Span.of_int_ms 50)) effect graph
  in
  let theme =
    let%arr dark = dark in
    if dark then Theme.dark else Theme.light
  in
  let chart_data =
    let%arr data = data and source = source in
    if String.equal source "SIM" then data
    else Tradecaml_bonsai.Data.of_feed feed ~symbol:source ~interval:(Interval.Minutes 1)
  in
  let indicators =
    let%arr shown = shown in
    List.filter_map indicator_choices ~f:(fun (label, spec) ->
        if List.mem shown label ~equal:String.equal then Some spec else None)
  in
  let tracks =
    let%arr source = source in
    if String.equal source "SIM" then [ buys; sells; cvd ] else []
  in
  let chart =
    Tradecaml_bonsai.component ~style ~theme ~indicators ~tracks ~tool ~magnet ~drawings
      ~name:(Bonsai.map source ~f:(fun s -> s ^ " · 1m"))
      ~on_hover:(Bonsai.map set_hovered ~f:Fn.id) ~on_tool:(Bonsai.map set_tool ~f:Fn.id)
      ~on_drawings:(Bonsai.map set_drawings ~f:Fn.id) chart_data
  in
  let%arr chart = chart and style = style and set_style = set_style and dark = dark and set_dark = set_dark
  and live = live and set_live = set_live and hovered = hovered and source = source
  and set_source = set_source and shown = shown and set_shown = set_shown and tool = tool
  and set_tool = set_tool and magnet = magnet and set_magnet = set_magnet and drawings = drawings
  and set_drawings = set_drawings in
  let toggle label =
    set_shown
      (if List.mem shown label ~equal:String.equal then List.filter shown ~f:(fun l -> not (String.equal l label))
       else shown @ [ label ])
  in
  Vdom.Node.div
    ~attrs:[ Vdom.Attr.class_ "page"; Vdom.Attr.create "data-theme" (if dark then "dark" else "light") ]
    [ Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "bar" ]
        ([ Vdom.Node.span ~attrs:[ Vdom.Attr.class_ "brand" ] [ Vdom.Node.text "tradecaml × Bonsai" ];
           select ~title:"Data"
             ~options:
               (("SIM", "SIM · generated, live")
               :: List.map feed.symbols ~f:(fun (s : Feed.symbol) -> (s.name, s.name ^ " · feed")))
             ~current:source ~on_change:set_source;
           select ~title:"Chart type"
             ~options:(List.map Style.all ~f:(fun s -> (Style.name s, Style.label s)))
             ~current:(Style.name style)
             ~on_change:(fun n -> match Style.of_name n with Some s -> set_style s | None -> Effect.Ignore);
           button ~label:(if dark then "Light" else "Dark") ~on_click:(set_dark (not dark)) ();
           button ~on:live ~label:"Live" ~on_click:(set_live (not live)) () ]
        @ List.map indicator_choices ~f:(fun (label, _) ->
              button ~on:(List.mem shown label ~equal:String.equal) ~label ~on_click:(toggle label) ())
        @ if String.equal source "SIM" then [ readout hovered ] else []);
      Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "bar" ]
        (List.map tools ~f:(fun (label, k) ->
             let on = tool_equal tool (Some k) in
             button ~on ~label ~on_click:(set_tool (if on then None else Some k)) ())
        @ [ button ~on:magnet ~label:"Magnet" ~on_click:(set_magnet (not magnet)) ();
            button ~label:"Clear" ~on_click:(set_drawings []) ();
            Vdom.Node.span
              ~attrs:[ Vdom.Attr.class_ "readout" ]
              [ Vdom.Node.text (Int.to_string (List.length drawings) ^ " drawings") ] ]);
      Vdom.Node.div ~attrs:[ Vdom.Attr.class_ "chart" ] [ chart ] ]

let () = Bonsai_web.Start.start component
