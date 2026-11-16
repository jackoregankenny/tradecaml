(** A minimal sparkline: a {!Tradecaml.Series.t} as a line filling a small
    canvas, scaled to its own range, with a dot on the last value. No axes,
    no input.

    {!draw} paints one into a rect of any canvas, so a table cell and the
    standalone widget share it. {!create} makes that widget, the smallest
    on the kit's plumbing, and [spark.ml] is the pattern to copy: a
    {!Surface} with one layer, a {!Frame} client in the page's shared
    animation loop, {!Paint} rebuilt when the pixel ratio changes, and
    {!Tradecaml.Lod} to reduce the series to the canvas's width. A page of
    them repaints in one animation frame, and an idle one costs nothing.
    The steps, from create to destroy, are in [src/web/README.md].

    {[
      let s = Spark.create ~parent series in
      Series.append series x y;
      Spark.changed s   (* redraw on the next frame *)
    ]} *)

open Tradecaml

val draw : Canvas.t -> Paint.t -> dpr:float -> width:float -> View.rect -> Series.t -> unit
(** [draw c paint ~dpr ~width r series] draws a sparkline filling [r]
    (device px) of any canvas, as a table cell would: the line [width]
    device px wide in [paint.line], clipped to [r], with the dot inset so
    it stays inside. Nothing for fewer than two points; [r] is not
    cleared first. *)

(** {2 The widget} *)

type t

val create : ?theme:Theme.t -> parent:Jsx.t -> Series.t -> t
(** Mount a sparkline filling [parent], which must have a size. *)

val changed : t -> unit
(** The series was mutated (appended to, its last value set): redraw on
    the next frame. *)

val set_series : t -> Series.t -> unit
val set_theme : t -> Theme.t -> unit
val destroy : t -> unit
