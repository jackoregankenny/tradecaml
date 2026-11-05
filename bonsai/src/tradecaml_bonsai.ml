open! Core
open! Js_of_ocaml
open! Bonsai_web
open Bonsai.Let_syntax
open Tradecaml
module Chart = Tradecaml_web.Chart
module Jsx = Tradecaml_web.Jsx

module Data = struct
  type source = Line of Series.t | Bars of Bars.t
  type t = { source : source; version : int }

  let of_series s = { source = Line s; version = Series.version s }
  let of_bars b = { source = Bars b; version = Bars.version b }
  let source t = t.source

  let same_source a b =
    match (a.source, b.source) with
    | Line x, Line y -> phys_equal x y
    | Bars x, Bars y -> phys_equal x y
    | Line _, Bars _ | Bars _, Line _ -> false

  let equal a b = same_source a b && a.version = b.version
end

module Input = struct
  type t = {
    data : Data.t;
    style : Style.t;
    theme : Theme.t;
    renderer : Chart.renderer_kind;
    name : string;
    on_hover : (int option -> unit Effect.t) option;
  }

  let sexp_of_t t = Sexp.Atom ("tradecaml chart: " ^ t.name)
end

module State = struct
  type t = {
    chart : Chart.t;
    mutable last_x : float;  (* last x the chart has drawn, for live follow *)
    mutable on_hover : (int option -> unit Effect.t) option;
  }

  let sexp_of_t _ = Sexp.Atom "<tradecaml chart>"
end

let last_x chart =
  let m = Chart.source chart in
  if Model.length m = 0 then Float.neg_infinity else Model.last_x m

let apply_style chart (input : Input.t) =
  match Data.source input.data with
  | Bars _ -> Chart.set_chart_style chart input.style
  | Line _ -> ()

module Widget = struct
  type dom = Dom_html.divElement

  module Input = Input
  module State = State

  let name = "tradecaml-chart"

  let create (input : Input.t) =
    let el = Dom_html.createDiv Dom_html.document in
    el##.style##.width := Js.string "100%";
    el##.style##.height := Js.string "100%";
    el##.style##.position := Js.string "relative";
    let parent = Jsx.inj el in
    let chart =
      match Data.source input.data with
      | Line s -> Chart.create ~theme:input.theme ~renderer:input.renderer ~name:input.name ~parent s
      | Bars b ->
          Chart.create_candles ~theme:input.theme ~renderer:input.renderer ~name:input.name ~parent b
    in
    apply_style chart input;
    let state = { State.chart; last_x = last_x chart; on_hover = input.on_hover } in
    (* Crosshair changes become Bonsai effects. They fire from the chart's
       animation frame, outside any DOM event handler. *)
    Chart.set_on_hover chart (fun i ->
        Option.iter state.on_hover ~f:(fun f ->
            Vdom.Effect.Expert.handle_non_dom_event_exn (f (if i < 0 then None else Some i))));
    (state, el)

  let update ~(prev_input : Input.t) ~(input : Input.t) ~(state : State.t) ~element =
    let chart = state.chart in
    if not (phys_equal prev_input.theme input.theme) then Chart.set_theme chart input.theme;
    (match (prev_input.renderer, input.renderer) with
    | Webgpu, Webgpu | Canvas2d, Canvas2d -> ()
    | _ -> Chart.set_renderer chart input.renderer);
    if not (String.equal prev_input.name input.name) then Chart.set_name chart input.name;
    state.on_hover <- input.on_hover;
    if not (Data.same_source prev_input.data input.data) then begin
      match Data.source input.data with
      | Line s -> Chart.set_series chart s
      | Bars b -> Chart.set_bars chart b
    end
    else if not (Data.equal prev_input.data input.data) then
      Chart.data_changed chart ~prev_last_x:state.last_x;
    if not (phys_equal prev_input.style input.style) then apply_style chart input;
    state.last_x <- last_x chart;
    (state, element)

  let destroy ~prev_input:_ ~(state : State.t) ~element:_ = Chart.destroy state.chart
  let to_vdom_for_testing = `Sexp_of_input
end

let widget = Staged.unstage (Vdom.Node.widget_of_module (module Widget))

let view ?(style = Style.Candles) ?(theme = Theme.dark) ?(renderer = Chart.Webgpu) ?(name = "") ?on_hover data =
  widget { Input.data; style; theme; renderer; name; on_hover }

let component ?(style = Bonsai.return Style.Candles) ?(theme = Bonsai.return Theme.dark) ?(renderer = Bonsai.return Chart.Webgpu)
    ?(name = Bonsai.return "") ?on_hover data =
  let on_hover =
    match on_hover with None -> Bonsai.return None | Some f -> Bonsai.map f ~f:Option.some
  in
  let%arr data = data and style = style and theme = theme and renderer = renderer and name = name
  and on_hover = on_hover in
  view ~style ~theme ~renderer ~name ?on_hover data
