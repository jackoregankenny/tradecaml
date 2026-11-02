(** Visible-range volume profile: the volume traded at each price over the
    bars in view, split by rising and falling bars, with the point of
    control (POC) and the 70% value area.

    Each bar's volume is spread evenly over its low–high range. Rows are
    pinned to multiples of a nice price step, and the histogram follows the
    view incrementally: panning costs the bars that scroll in or out, a live
    tick costs one bar, and zooming rebuilds only when the step crosses a
    power of ten. *)

type out

val out : unit -> out

val compute :
  Bars.t -> View.t -> View.rect -> log:bool -> row_px:float -> width:float -> line:float -> out -> unit
(** Profile of the bars overlapping the view, as rectangles growing left
    from the right edge of the rect: rows about [row_px] device px tall, the
    busiest [width] px wide, and a POC line [line] px thick across the rect.
    [log]: the view's y is log price. *)

(** {2 Output}

    Rectangles in {!Candles}' layout ([x0 y0 x1 y1 kind]). *)

val rects : out -> Float.Array.t
val length : out -> int
val kind_va_up : float
val kind_va_down : float
val kind_up : float
val kind_down : float
val kind_poc : float

(** {2 The histogram} *)

val step : out -> float
(** Row height in price: row [k] covers [\[k * step, (k + 1) * step)]. *)

val row : out -> int -> float
(** Volume in row [k] over the bars of the last {!compute}. *)

val row_up : out -> int -> float
val row_down : out -> int -> float
val total : out -> float

val poc : out -> int
(** Busiest row, [min_int] when there's no volume. *)

val va_lo : out -> int
val va_hi : out -> int
(** Value area rows [\[va_lo, va_hi\]], around the POC. *)
