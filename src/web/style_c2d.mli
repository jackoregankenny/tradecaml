(** Canvas 2D drawing for the bar styles both renderers share. The
    footprint and Kagi / point & figure draw on the chart's background
    layer whatever the series renderer, so they look the same in WebGPU
    and Canvas 2D; {!heat} is the Canvas 2D renderer's heatmap. All take
    the model being drawn and draw in its plot rect, in device px. *)

open Tradecaml

val heat : C2d.t -> canvas:Jsx.t -> theme:Theme.t -> Model.t -> Book.t -> k:int -> log:bool -> unit
(** The visible depth of [book] at level [k] (groups of [2^k] bars) as an
    image, one pixel per group and price row, drawn over the plot without
    smoothing. [canvas] is a scratch canvas reused between frames. *)

val footprint : C2d.t -> Paint.t -> dpr:float -> Model.t -> Bars.t -> Footprint.t -> i0:int -> i1:int -> unit
(** Bars [\[i0, i1)] as footprints. Per bar: a thin candle on the left,
    then a cell per price row tinted by its delta (ask - bid), bid volume
    left of the middle and ask volume right of it, the busiest row (the
    bar's POC) outlined, diagonal imbalances in bold, and the bar's delta
    underneath. Rows merge 1, 2, 5, 10... ticks to stay at least 15 px
    tall. [bars] must not be empty. *)

val bricks : C2d.t -> Paint.t -> dpr:float -> Model.t -> Bars.t -> Bricks.t -> Style.t -> i0:int -> i1:int -> unit
(** Bricks [\[i0, i1)] (one bar each) as Kagi lines ([Style.Kagi]) or
    point & figure columns (any other style). *)
