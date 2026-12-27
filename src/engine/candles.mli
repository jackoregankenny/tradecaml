@@ portable

(** Candle and volume geometry with level of detail.

    Bar [i] is drawn at x = [i], so a {!View.t} for candles is in bar units.
    When bars would be narrower than [min_px], groups of 2{^k} consecutive
    bars are merged into one candle (first open, highest high, lowest low,
    last close, summed volume). Merged levels are cached, and edits or
    appends only recompute the groups they touch. Steady state allocates
    nothing.

    Output is a list of rectangles in device pixels, snapped to whole pixels:
    first the candles (wick and body), then the volume bars. *)

type out : mutable_data

val out : unit -> out

val compute :
  Bars.t ->
  View.t ->
  price:View.rect ->
  volume:View.rect ->
  min_px:float ->
  wick:float ->
  out ->
  unit
(** Fill [out] for the view. Candles are clipped to nothing outside the
    view's bars but may extend past [price] vertically when the price scale
    is not autoscaled. Volume bars fill [volume] up to the visible maximum
    (with 10% headroom); pass a zero-height rect to skip them. [wick] is the
    wick width in device pixels. *)

(** How each bar is drawn: filled candles; hollow candles (coloured against
    the previous close, hollow when close > open); OHLC bars (high–low line
    with open and close ticks); or nothing but the volume bars, for line
    styles. *)
type layout = Body | Hollow | Ohlc | Hidden | High_low | Band | Columns | Volume_width
(** [High_low]: a body over the whole range. [Band]: slot-wide fills from
    high to close and close to low ({!kind_band_up} / {!kind_band_down}).
    [Columns]: from the close down to the pane's bottom, coloured against the
    previous close. [Volume_width]: candle bodies as wide as their volume,
    relative to the busiest in view. *)

val kind_band_up : float
val kind_band_down : float

val set_layout : out -> layout -> unit
(** Default [Body]. *)

val set_log : out -> bool -> unit
(** Log price scale: map prices through {!View.log_y}, the view's y range
    being in log units. Candles with non-positive prices are skipped. *)

val warm : Bars.t -> out -> unit
(** Build every merged level now (O(n), ~10 ms per million bars), so the
    first zoom-out doesn't pay for it mid-gesture. Optional. *)

val stride : int
(** Floats per rectangle in {!rects}: x0, y0, x1, y1, kind. *)

val kind_up : float
val kind_down : float
val kind_vol_up : float
val kind_vol_down : float

val rects : out -> Float.Array.t
(** Valid until the next [compute]. *)

val candle_rects : out -> int
(** Number of candle rectangles, at the start of {!rects}. *)

val volume_rects : out -> int
(** Number of volume rectangles, after the candles. *)

val group : out -> int
val origin : out -> int
(** {!Bars.origin} of the bars at the last call: groups are pinned to it. *)

(** Bars per candle at the last [compute] (a power of two). *)

val visible : out -> int
(** Bars in the view. *)

val drawn : out -> int
(** Candles drawn. *)

val volume_top : out -> float
(** The volume value at the top of the volume rect. *)

(** {2 The candle under a bar}

    Values of the group containing bar [i] at the last [compute]'s level:
    the bar itself when nothing is merged or after [warm].
    @raise Invalid_argument for indices outside the last bar range. *)

val group_open : out -> int -> float
val group_high : out -> int -> float
val group_low : out -> int -> float
val group_close : out -> int -> float
val group_volume : out -> int -> float
