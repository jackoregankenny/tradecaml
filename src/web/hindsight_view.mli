(** Canvas map of tiny passive orders on a {!Ui.Fill_map}. The initial
    window follows the last 30 minutes, fitting the sampled touch with
    24 to 512 one-tick rows. Wheel or +/- zoom time down to one second,
    drag or arrows pan, double-click or Home restores follow. Hover to
    trace a fill, click to pin or release, Escape clears. From the keyboard,
    Enter pins the order under the pointer or in the middle, and arrows then
    move it. A pinned order is also described in a [role="status"] element.

    {[
      let v = Hindsight_view.create ~parent map in
      Ui.Fill_map.set_horizon map 60.;
      Hindsight_view.changed v
    ]} *)

type t

val create :
  ?theme:Tradecaml.Theme.t -> ?mode:Ui.Fill_map.mode -> ?format:(int -> string) ->
  parent:Jsx.t -> Ui.Fill_map.t -> t
(** Mount in a sized parent. Defaults to dark, outcome and integer ticks.
    [format] labels a tick for the price axis and tooltip. Use Unix seconds
    within the calendar range of [Tradecaml.Ticks] and prices in the middle
    half of the JS int range. O(1) plus the first frame. *)

val changed : t -> unit
(** Queue after appends or a horizon edit. O(1). A map frame costs one
    raster and O(columns * (rows + log(events + 1))) for painting, with
    one column per CSS pixel up to 2000. The pixels are reused until the
    size or number of rows changes. Pointer frames cost a probe plus
    the visible events between fill and horizon. *)

val set_mode : t -> Ui.Fill_map.mode -> unit
val set_theme : t -> Tradecaml.Theme.t -> unit
val destroy : t -> unit
(** O(1) for fixed colour tables. Destroy detaches and cancels. *)
