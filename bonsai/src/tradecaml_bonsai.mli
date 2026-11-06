(** Bonsai component for the tradecaml chart: a line, or bars in any
    {!Style.t} with indicators and tracks, from your own bars or a feed.

    {[
      let%sub data, set_data = Bonsai.state (Data.of_series series) graph in
      Tradecaml_bonsai.component ~theme data
    ]}

    Series and bars are mutable and large, so the component takes a {!Data.t}
    snapshot instead: the data plus its version. To change the data, mutate
    it and publish a fresh snapshot with {!Data.of_series} or {!Data.of_bars};
    the chart redraws, recomputing only the LOD columns that changed, and
    keeps scrolling with the latest point if it was on screen.

    Indicators and tracks are declared as lists: on each update the chart
    adds what's new and removes what's gone, and keeps the rest (with their
    computed values). Built-in indicator specs compare by value, custom ones
    and tracks by identity, so build those once (e.g. at the top level or in
    [Bonsai.state]), not on every render. *)

open! Core
open! Bonsai_web
open Tradecaml

module Data : sig
  type t
  type source =
    | Line of Series.t
    | Bars of Bars.t
    | Feed of { feed : Feed.t; symbol : string; interval : Interval.t }

  val of_series : Series.t -> t
  (** Snapshot the series at its current version. *)

  val of_bars : Bars.t -> t

  val of_feed : Feed.t -> symbol:string -> interval:Interval.t -> t
  (** Bars from a feed (history paged in as you scroll, live trades). A new
      symbol or interval on the same feed switches in place. *)

  val source : t -> source
  val equal : t -> t -> bool
end

val view :
  ?style:Style.t ->
  ?theme:Theme.t ->
  ?renderer:Tradecaml_web.Chart.renderer_kind ->
  ?name:string ->
  ?indicators:Indicator.spec list ->
  ?tracks:Track.t list ->
  ?tool:Drawing.kind ->
  ?magnet:bool ->
  ?drawings:Drawing.t list ->
  ?on_hover:(int option -> unit Effect.t) ->
  ?on_tool:(Drawing.kind option -> unit Effect.t) ->
  ?on_drawings:(Drawing.t list -> unit Effect.t) ->
  Data.t ->
  Vdom.Node.t
(** A chart filling its parent. [style] (default candles), [indicators]
    and [tracks] apply to bars and can change at any time; a line ignores
    them. After {!Track.add}, the chart redraws at the next update (any
    input change, such as a new data snapshot). [on_hover] receives the
    index of the point under the crosshair, or [None] when the pointer
    leaves the plot.

    Drawing: [tool] arms a drawing tool (click once for horizontal and
    vertical lines, twice for the rest); the chart drops it after placing
    one and reports that through [on_tool], so keep the tool in state and
    pass its setter. [on_drawings] receives the full list after every
    change (placing, dragging, deleting with Del). Give [drawings] to set
    them (e.g. restored with {!Drawing.of_string}); passing back the list
    [on_drawings] reported doesn't reset anything. Without [drawings] the
    chart keeps its own. *)

val component :
  ?style:Style.t Bonsai.t ->
  ?theme:Theme.t Bonsai.t ->
  ?renderer:Tradecaml_web.Chart.renderer_kind Bonsai.t ->
  ?name:string Bonsai.t ->
  ?indicators:Indicator.spec list Bonsai.t ->
  ?tracks:Track.t list Bonsai.t ->
  ?tool:Drawing.kind option Bonsai.t ->
  ?magnet:bool Bonsai.t ->
  ?drawings:Drawing.t list Bonsai.t ->
  ?on_hover:(int option -> unit Effect.t) Bonsai.t ->
  ?on_tool:(Drawing.kind option -> unit Effect.t) Bonsai.t ->
  ?on_drawings:(Drawing.t list -> unit Effect.t) Bonsai.t ->
  Data.t Bonsai.t ->
  Vdom.Node.t Bonsai.t
