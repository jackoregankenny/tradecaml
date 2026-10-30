(** Bonsai component for the tradecaml chart: a line, or bars in any
    {!Style.t}.

    {[
      let%sub data, set_data = Bonsai.state (Data.of_series series) graph in
      Tradecaml_bonsai.component ~theme data
    ]}

    Series and bars are mutable and large, so the component takes a {!Data.t}
    snapshot instead: the data plus its version. To change the data, mutate
    it and publish a fresh snapshot with {!Data.of_series} or {!Data.of_bars};
    the chart redraws, recomputing only the LOD columns that changed, and
    keeps scrolling with the latest point if it was on screen. *)

open! Core
open! Bonsai_web
open Tradecaml

module Data : sig
  type t
  type source = Line of Series.t | Bars of Bars.t

  val of_series : Series.t -> t
  (** Snapshot the series at its current version. *)

  val of_bars : Bars.t -> t
  val source : t -> source
  val equal : t -> t -> bool
end

val view :
  ?style:Style.t ->
  ?theme:Theme.t ->
  ?renderer:Tradecaml_web.Chart.renderer_kind ->
  ?name:string ->
  ?on_hover:(int option -> unit Effect.t) ->
  Data.t ->
  Vdom.Node.t
(** A chart filling its parent. [style] (default candles) applies to bars and
    can change at any time; a line ignores it. [on_hover] receives the index of the point
    under the crosshair, or [None] when the pointer leaves the plot. *)

val component :
  ?style:Style.t Bonsai.t ->
  ?theme:Theme.t Bonsai.t ->
  ?renderer:Tradecaml_web.Chart.renderer_kind Bonsai.t ->
  ?name:string Bonsai.t ->
  ?on_hover:(int option -> unit Effect.t) Bonsai.t ->
  Data.t Bonsai.t ->
  Vdom.Node.t Bonsai.t
