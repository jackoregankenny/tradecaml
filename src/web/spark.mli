(** A minimal sparkline: a {!Tradecaml.Series.t} as a line filling a small
    canvas, scaled to its own range, with a dot on the last value. No axes,
    no input.

    It is the smallest widget on the kit's plumbing, and [spark.ml] is the
    pattern to copy: a {!Surface} with one layer, a {!Frame} client in the
    page's shared animation loop, {!Paint} rebuilt when the pixel ratio
    changes, and {!Tradecaml.Lod} to reduce the series to the canvas's
    width. A page of them repaints in one animation frame, and an idle one
    costs nothing.

    {[
      let s = Spark.create ~parent series in
      Series.append series x y;
      Spark.changed s   (* redraw on the next frame *)
    ]} *)

open Tradecaml

type t

val create : ?theme:Theme.t -> parent:Jsx.t -> Series.t -> t
(** Mount a sparkline filling [parent], which must have a size. *)

val changed : t -> unit
(** The series was mutated (appended to, its last value set): redraw on
    the next frame. *)

val set_series : t -> Series.t -> unit
val set_theme : t -> Theme.t -> unit
val destroy : t -> unit
