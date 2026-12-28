(** Linked histograms. Drag a range to filter the other charts. Drag
    either edge to resize it, or the middle to move it. Click for one
    bar, double-click or Escape to clear. With focus, use Left and Right
    to inspect, Shift with either to select a range and Enter for one bar.

    {[
      let view = Slice_view.create charts in
      Slice_view.mount view ~parent ~title:"Spread in ticks" ~chart:0 spread;
      Slice_view.set_on_select view (fun () -> report (Slice.Charts.kept charts))
    ]} *)

type t
type measure = Average | Total

val create :
  ?theme:Tradecaml.Theme.t -> ?measure:measure -> ?format:(float -> string) -> ?noun:string ->
  Slice.Charts.t -> t
(** O(1). Defaults to dark, average per row and two decimal places.
    [format] labels outcomes and their errors, in the units given to
    {!Slice.Charts.add}. [noun] says what a row is, by default ["trades"]. Whiskers span one standard error on either side.
    The grey strip shows counts, outlined at the unfiltered counts. *)

val mount : t -> parent:Jsx.t -> title:string -> chart:int -> Slice.Axis.t -> unit
(** Add one chart to a sized parent. Use the same axis you binned with.
    [chart] counts from zero. Raises [Invalid_argument] for a missing
    chart, mismatched bin count or a destroyed view. O(bins) plus drawing.
    Pointer entry prepares the chart with {!Slice.Charts.focus}. *)

val changed : t -> unit
(** Call after appending rows or changing selections from code.
    O(1) to schedule a shared frame, O(charts + mounted bars) to draw. *)

val set_on_select : t -> (unit -> unit) -> unit
(** Replace the callback invoked after each user change, including
    successive changes during a drag. O(1). *)

val set_measure : t -> measure -> unit
(** O(1) plus drawing. *)

val set_theme : t -> Tradecaml.Theme.t -> unit
val destroy : t -> unit
(** O(mounted charts) plus drawing for a theme change. Destroy cancels
    drawing and removes all the view's controls and canvases. *)
