(** Kagi lines and point & figure columns in Canvas 2D, from
    {!Tradecaml.Bricks}. Kagi: a vertical line per brick, thick in the up
    colour while yang and thin in the down colour while yin, joined by
    horizontals. Point & figure: an X per box of a rising column, an O per
    box of a falling one, or a solid bar per column when boxes are too
    small to draw. *)

open Tradecaml

val draw :
  Canvas.t -> Paint.t -> dpr:float -> Model.t -> Bars.t -> Bricks.t -> kagi:bool -> i0:int -> i1:int -> unit
(** Bricks [\[i0, i1)] (one bar each of [bars]) in the model's plot: Kagi
    with [kagi], point & figure otherwise. *)
