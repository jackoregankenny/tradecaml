(** Bonsai component for the tradecaml line chart.

    {[
      let%sub data, set_data = Bonsai.state (Data.of_series series) graph in
      Tradecaml_bonsai.component ~theme data
    ]}

    A {!Series.t} is mutable and large, so the component takes a {!Data.t}
    snapshot instead: the series plus its version. To change the data,
    mutate the series and publish a fresh snapshot with {!Data.of_series};
    the chart redraws, recomputing only the LOD columns that changed, and
    keeps scrolling with the latest point if it was on screen. *)

open! Core
open! Bonsai_web
open Tradecaml

module Data : sig
  type t

  val of_series : Series.t -> t
  (** Snapshot the series at its current version. *)

  val series : t -> Series.t
  val equal : t -> t -> bool
end

val view :
  ?theme:Theme.t ->
  ?renderer:Tradecaml_web.Chart.renderer_kind ->
  ?name:string ->
  ?on_hover:(int option -> unit Effect.t) ->
  Data.t ->
  Vdom.Node.t
(** A chart filling its parent. [on_hover] receives the index of the point
    under the crosshair, or [None] when the pointer leaves the plot. *)

val component :
  ?theme:Theme.t Bonsai.t ->
  ?renderer:Tradecaml_web.Chart.renderer_kind Bonsai.t ->
  ?name:string Bonsai.t ->
  ?on_hover:(int option -> unit Effect.t) Bonsai.t ->
  Data.t Bonsai.t ->
  Vdom.Node.t Bonsai.t
