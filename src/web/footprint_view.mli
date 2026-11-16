(** {!Tradecaml.Footprint} bars in Canvas 2D. Per bar: a thin candle on the
    left, then one cell per price row tinted by its delta (ask - bid), bid
    volume left of the middle and ask volume right of it, the busiest row
    outlined, diagonal imbalances in bold, and the bar's delta underneath.
    Rows merge 1, 2, 5, 10... ticks to stay at least 15 px tall; numbers
    show only when cells are wide enough. *)

open Tradecaml

val draw :
  Canvas.t -> Paint.t -> up:Jsx.t array -> down:Jsx.t array -> dpr:float -> Model.t -> Bars.t ->
  Footprint.t -> i0:int -> i1:int -> unit
(** Bars [\[i0, i1)] of [bars] (not empty), in the model's plot. [up] and
    [down] are 8 cell tints each, faint to strong. *)
