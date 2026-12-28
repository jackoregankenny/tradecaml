(** Profit over time. Drag across the line to measure a stretch, drag an
    edge to resize it or the middle to move it. Click or press Escape to
    clear. Scroll sideways to pan, wheel or pinch to zoom. Left and Right
    inspect the line, Shift extends a selection, Home and End go to the
    first and newest rows, and + and - zoom.

    {[
      let view = Profit_view.create ~parent curve in
      Profit.Curve.record curve ~time [| profit |];
      Profit_view.changed view
    ]} *)

type t

val create :
  ?theme:Tradecaml.Theme.t -> ?format:(float -> string) -> ?names:string array ->
  parent:Jsx.t -> Profit.Curve.t -> t
(** Fill a sized parent. Rows are equally spaced, even at the same time.
    Times are UTC seconds since the epoch. Defaults to dark and whole
    amounts with thousands separators. [format] writes amounts in the
    curve's units, without a plus sign. Each amount is rounded by itself,
    so the parts on screen can add up to slightly more or less than the
    profit. If [format] raises, the picture may be half drawn until the next
    change. Supply one name per part to show the breakdown. Raises
    [Invalid_argument] for a different count.
    O(parts) plus drawing. *)

val changed : t -> unit
(** Call after recording rows. A view at the newest row follows new rows,
    keeping its row count when zoomed in. Selections stay on their rows.
    O(1) to request one shared frame. With the curve index, drawing costs
    O(width × log n + log² n + parts) for n rows and width in device pixels. *)

val select : t -> first:int -> last:int -> unit
(** Select rows, counted from zero, without moving the view. O(1) plus
    drawing. Raises [Invalid_argument] unless both rows exist and
    [first <= last]. *)

val clear : t -> unit
(** Forget the selection. O(1) plus drawing. *)

val first : t -> int
val last : t -> int
(** The rows measured, inclusive. The selection if any, otherwise the
    rows in view. Both return [-1] for an empty curve. O(1). *)

val set_on_select : t -> (unit -> unit) -> unit
(** Replace the callback run after each user change to the selection,
    including during a drag. {!first} and {!last} are already the new ones.
    Programmatic changes don't call it. O(1). *)

val show : t -> from:float -> until:float -> unit
(** Show the rows in this closed time interval, including ties. If there
    are none, show the preceding row or the first available row. An empty
    curve stays in show-all mode. O(log n) plus drawing.
    Raises [Invalid_argument] for reversed or nonfinite times. *)

val show_all : t -> unit
(** Fit all rows, including future ones. O(1) plus drawing. *)

val set_theme : t -> Tradecaml.Theme.t -> unit
val destroy : t -> unit
(** O(parts) plus drawing for a theme change. Destroy cancels pending
    drawing and removes the view, its listeners and its observer. O(1). *)
