(** Compare every live result with a backtest. Point or touch to read
    both charts. Left and Right move one row, Home and End jump to the
    first and last, Escape clears the reading.

    {[
      let view = Still_view.create ~parent history in
      Tradecaml.Still.add history profit;
      Still_view.changed view
    ]} *)

type t

val create :
  ?theme:Tradecaml.Theme.t -> ?format:(float -> string) -> ?unit:string ->
  ?label:(int -> string) -> parent:Jsx.t -> Tradecaml.Still.t -> t
(** Fill a sized parent. Defaults to dark, two decimal places and one
    result per "day". Give [unit] in the singular (plural adds s).
    [label] names a zero-based row, by default "Day 1" for row zero.
    [format] writes a signed amount without a leading plus. Each amount
    rounds separately, and a gap that rounds to nothing is "about the
    same". The alarm uses unrounded values. Long labels may be skipped or
    shortened. A small box only shows the headline. If a callback raises,
    the frame may be incomplete until the next change. O(n) time and
    space for n rows, plus drawing. *)

val changed : t -> unit
(** Call after one or more [Still.add]s. Amortised O(1) per new row to
    keep the running averages and request a shared frame. A full redraw
    reads the extremes of each group of 32 rows and checks individual
    rows at pixel boundaries. O(n + width) time with O(width) points
    in device pixels. The first alarm takes O(log n) to find. Moving
    the reading alone costs O(1), apart from writing the words. *)

val set_theme : t -> Tradecaml.Theme.t -> unit
val destroy : t -> unit
(** O(1) plus a redraw for the theme. Destroy cancels pending drawing
    and removes the view, listeners and resize observer in O(1). *)
