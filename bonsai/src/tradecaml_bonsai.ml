open! Core
open! Js_of_ocaml
open! Bonsai_web
open Bonsai.Let_syntax
open Tradecaml
module Chart = Tradecaml_web.Chart
module Jsx = Tradecaml_web.Jsx

module Data = struct
  type source =
    | Line of Series.t
    | Bars of Bars.t
    | Feed of { feed : Feed.t; symbol : string; interval : Interval.t }

  type t = { source : source; version : int }

  let of_series s = { source = Line s; version = Series.version s }
  let of_bars b = { source = Bars b; version = Bars.version b }
  let of_feed feed ~symbol ~interval = { source = Feed { feed; symbol; interval }; version = 0 }
  let source t = t.source

  let same_source a b =
    match (a.source, b.source) with
    | Line x, Line y -> phys_equal x y
    | Bars x, Bars y -> phys_equal x y
    | Feed x, Feed y -> phys_equal x.feed y.feed
    | (Line _ | Bars _ | Feed _), _ -> false

  let equal a b =
    same_source a b && a.version = b.version
    &&
    match (a.source, b.source) with
    | Feed x, Feed y -> String.equal x.symbol y.symbol && Interval.equal x.interval y.interval
    | _ -> true

  let candles t = match t.source with Line _ -> false | Bars _ | Feed _ -> true
end

(* Built-in specs are compared by value (they're rebuilt on every render);
   a custom one by identity. *)
let spec_equal (a : Indicator.spec) (b : Indicator.spec) =
  match (a, b) with
  | Sma p, Sma q | Ema p, Ema q | Rsi p, Rsi q -> p = q
  | Bollinger (p, k), Bollinger (q, l) -> p = q && Float.equal k l
  | Macd (a, b, c), Macd (d, e, f) -> a = d && b = e && c = f
  | Vwap, Vwap -> true
  | Custom x, Custom y -> phys_equal x y
  | (Sma _ | Ema _ | Rsi _ | Bollinger _ | Macd _ | Vwap | Custom _), _ -> false

module Input = struct
  type t = {
    data : Data.t;
    style : Style.t;
    theme : Theme.t;
    renderer : Chart.renderer_kind;
    name : string;
    indicators : Indicator.spec list;
    tracks : Track.t list;
    tool : Drawing.kind option;
    magnet : bool;
    drawings : Drawing.t list option;
    on_hover : (int option -> unit Effect.t) option;
    on_tool : (Drawing.kind option -> unit Effect.t) option;
    on_drawings : (Drawing.t list -> unit Effect.t) option;
  }

  let sexp_of_t t = Sexp.Atom ("tradecaml chart: " ^ t.name)
end

module State = struct
  type t = {
    chart : Chart.t;
    mutable last_x : float;  (* last x the chart has drawn, for live follow *)
    mutable on_hover : (int option -> unit Effect.t) option;
    mutable shown : (Indicator.spec * Indicator.t) list;  (* indicators on the chart *)
    mutable tracks : Track.t list;  (* tracks on the chart *)
    mutable points : int;  (* their total length at the last update *)
    mutable on_tool : (Drawing.kind option -> unit Effect.t) option;
    mutable on_drawings : (Drawing.t list -> unit Effect.t) option;
    mutable drawings : Drawing.t list;  (* the list last set or reported *)
  }

  let sexp_of_t _ = Sexp.Atom "<tradecaml chart>"
end

let last_x chart =
  let m = Chart.source chart in
  if Model.length m = 0 then Float.neg_infinity else Model.last_x m

let apply_style chart (input : Input.t) =
  if Data.candles input.data then Chart.set_chart_style chart input.style

let points tracks = List.sum (module Int) tracks ~f:Track.length

(* Add and remove only what changed. Indicators and tracks need candles. *)
let sync_extras (state : State.t) (input : Input.t) =
  let chart = state.chart in
  let want = if Data.candles input.data then input.indicators else [] in
  let keep, drop =
    List.partition_tf state.shown ~f:(fun (s, _) -> List.mem want s ~equal:spec_equal)
  in
  List.iter drop ~f:(fun (_, ind) -> Chart.remove_indicator chart ind);
  let added =
    List.filter_map want ~f:(fun s ->
        if List.exists keep ~f:(fun (k, _) -> spec_equal k s) then None
        else Some (s, Chart.add_indicator chart s))
  in
  state.shown <- keep @ added;
  let want = if Data.candles input.data then input.tracks else [] in
  List.iter state.tracks ~f:(fun tr ->
      if not (List.mem want tr ~equal:phys_equal) then Chart.remove_track chart tr);
  List.iter want ~f:(Chart.add_track chart);
  state.tracks <- want;
  (* Points added to a track since the last update: redraw. *)
  let n = points want in
  if n <> state.points then Chart.invalidate chart;
  state.points <- n

(* A controlled [drawings] input is applied only when it isn't the list the
   chart last reported (or was given), so reporting doesn't loop. *)
let sync_drawings (state : State.t) (input : Input.t) =
  let chart = state.chart in
  if not (Option.equal phys_equal (Chart.tool chart) input.tool) then Chart.set_tool chart input.tool;
  if not (Bool.equal (Chart.magnet chart) input.magnet) then Chart.set_magnet chart input.magnet;
  match input.drawings with
  | Some ds when not (phys_equal ds state.drawings) ->
      state.drawings <- ds;
      Chart.set_drawings chart ds
  | _ -> ()

let connect chart = function
  | Data.Feed { feed; symbol; interval } -> Chart.connect chart feed ~symbol ~interval
  | Line _ | Bars _ -> ()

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
      | Feed _ ->
          Chart.create_candles ~theme:input.theme ~renderer:input.renderer ~name:input.name ~parent
            (Bars.create ())
    in
    connect chart (Data.source input.data);
    apply_style chart input;
    let state =
      { State.chart; last_x = last_x chart; on_hover = input.on_hover; shown = []; tracks = []; points = 0;
        on_tool = input.on_tool; on_drawings = input.on_drawings; drawings = [] }
    in
    sync_extras state input;
    sync_drawings state input;
    (* The chart clears the tool after placing, and reports every change. *)
    let fire f x = Vdom.Effect.Expert.handle_non_dom_event_exn (f x) in
    Chart.set_on_tool chart (fun k -> Option.iter state.on_tool ~f:(fun f -> fire f k));
    Chart.set_on_drawings_change chart (fun () ->
        state.drawings <- Chart.drawings chart;
        Option.iter state.on_drawings ~f:(fun f -> fire f state.drawings));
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
    state.on_tool <- input.on_tool;
    state.on_drawings <- input.on_drawings;
    if not (Data.same_source prev_input.data input.data) then begin
      match Data.source input.data with
      | Line s -> Chart.set_series chart s
      | Bars b -> Chart.set_bars chart b
      | Feed _ as src -> connect chart src
    end
    else if not (Data.equal prev_input.data input.data) then begin
      match (Data.source prev_input.data, Data.source input.data) with
      | Feed was, Feed now ->
          if not (String.equal was.symbol now.symbol) then Chart.set_symbol chart now.symbol;
          if not (Interval.equal was.interval now.interval) then Chart.set_interval chart now.interval
      | _ -> Chart.data_changed chart ~prev_last_x:state.last_x
    end;
    if not (phys_equal prev_input.style input.style) then apply_style chart input;
    sync_extras state input;
    sync_drawings state input;
    state.last_x <- last_x chart;
    (state, element)

  let destroy ~prev_input:_ ~(state : State.t) ~element:_ = Chart.destroy state.chart
  let to_vdom_for_testing = `Sexp_of_input
end

let widget = Staged.unstage (Vdom.Node.widget_of_module (module Widget))

let view ?(style = Style.Candles) ?(theme = Theme.dark) ?(renderer = Chart.Webgpu) ?(name = "")
    ?(indicators = []) ?(tracks = []) ?tool ?(magnet = false) ?drawings ?on_hover ?on_tool ?on_drawings data =
  widget
    { Input.data; style; theme; renderer; name; indicators; tracks; tool; magnet; drawings; on_hover;
      on_tool; on_drawings }

let component ?(style = Bonsai.return Style.Candles) ?(theme = Bonsai.return Theme.dark)
    ?(renderer = Bonsai.return Chart.Webgpu) ?(name = Bonsai.return "") ?(indicators = Bonsai.return [])
    ?(tracks = Bonsai.return []) ?(tool = Bonsai.return None) ?(magnet = Bonsai.return false) ?drawings
    ?on_hover ?on_tool ?on_drawings data =
  let opt = function None -> Bonsai.return None | Some f -> Bonsai.map f ~f:Option.some in
  let drawings = opt drawings and on_hover = opt on_hover and on_tool = opt on_tool
  and on_drawings = opt on_drawings in
  let%arr data = data and style = style and theme = theme and renderer = renderer and name = name
  and indicators = indicators and tracks = tracks and tool = tool and magnet = magnet
  and drawings = drawings and on_hover = on_hover and on_tool = on_tool and on_drawings = on_drawings in
  view ~style ~theme ~renderer ~name ~indicators ~tracks ?tool ~magnet ?drawings ?on_hover ?on_tool
    ?on_drawings data
