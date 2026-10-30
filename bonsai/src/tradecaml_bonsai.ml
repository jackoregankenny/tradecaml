open! Core
open! Js_of_ocaml
open! Bonsai_web
open Bonsai.Let_syntax
open Tradecaml
module Chart = Tradecaml_web.Chart
module Jsx = Tradecaml_web.Jsx

module Data = struct
  type t = { series : Series.t; version : int }

  let of_series series = { series; version = Series.version series }
  let series t = t.series
  let equal a b = phys_equal a.series b.series && a.version = b.version
end

module Input = struct
  type t = {
    data : Data.t;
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

let last_x s = if Series.length s = 0 then Float.neg_infinity else Series.last_x s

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
    let series = Data.series input.data in
    let chart =
      Chart.create ~theme:input.theme ~renderer:input.renderer ~name:input.name
        ~parent:(Jsx.inj el) series
    in
    let state = { State.chart; last_x = last_x series; on_hover = input.on_hover } in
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
    let series = Data.series input.data in
    if not (phys_equal (Data.series prev_input.data) series) then Chart.set_series chart series
    else if not (Data.equal prev_input.data input.data) then
      Chart.data_changed chart ~prev_last_x:state.last_x;
    state.last_x <- last_x series;
    (state, element)

  let destroy ~prev_input:_ ~(state : State.t) ~element:_ = Chart.destroy state.chart
  let to_vdom_for_testing = `Sexp_of_input
end

let widget = Staged.unstage (Vdom.Node.widget_of_module (module Widget))

let view ?(theme = Theme.dark) ?(renderer = Chart.Webgpu) ?(name = "") ?on_hover data =
  widget { Input.data; theme; renderer; name; on_hover }

let component ?(theme = Bonsai.return Theme.dark) ?(renderer = Bonsai.return Chart.Webgpu)
    ?(name = Bonsai.return "") ?on_hover data =
  let on_hover =
    match on_hover with None -> Bonsai.return None | Some f -> Bonsai.map f ~f:Option.some
  in
  let%arr data = data and theme = theme and renderer = renderer and name = name
  and on_hover = on_hover in
  view ~theme ~renderer ~name ?on_hover data
