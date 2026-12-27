@@ portable

(* The range, geometry and public value area result are shared scratch space. *)

(** Visible-range volume profile: the volume traded at each price over the
    bars in view, split by rising and falling bars, with the point of
    control (POC) and the 70% value area.

    Each bar's volume is spread evenly over its low–high range. Rows are
    pinned to multiples of a nice price step, and the histogram follows the
    view incrementally: panning costs the bars that scroll in or out, a live
    tick costs one bar, and zooming rebuilds only when the step crosses a
    power of ten. *)

type out : mutable_data

val out : unit -> out

val compute :
  Bars.t -> View.t -> View.rect -> log:bool -> row_px:float -> width:float -> line:float -> out -> unit @@ nonportable
(** Profile of the bars overlapping the view, as rectangles growing left
    from the right edge of the rect: rows about [row_px] device px tall, the
    busiest [width] px wide, and a POC line [line] px thick across the rect.
    [log]: the view's y is log price. With no visible bars or no usable
    prices, the total is zero and the value area is empty.
    @raise Invalid_argument for a non-finite or zero step, absolute price
    divided by step at least [max_int - 256], or a span of [max_int / 32]
    steps or more. *)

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

(** {2 Shared with session profiles} *)

type va = { mutable poc : int; mutable lo : int; mutable hi : int }

val va : va @@ nonportable
(** Result of {!value_area}: POC and value area rows, [poc = -1] when empty. *)

val value_area : Float.Array.t -> Float.Array.t -> int -> unit @@ nonportable
(** [value_area u d n]: POC and 70% value area of rows [\[0, n)] whose
    sizes are [u.(k) +. d.(k)], into {!va}.
    @raise Invalid_argument if [n] is negative or exceeds either length. *)

val kind_separator : float

val ramp_strong : float
val ramp_faint : float
val ramp_soft : float
val ramp_whisper : float
(** Gradient families, by opacity: strong and faint for marks drawn alone,
    soft and whisper for profiles drawn behind candles. *)

val kind_ramp : float -> float -> float
(** [kind_ramp family t]: kind of a rectangle coloured along the theme's
    gradient at [t] in [\[0, 1\]]. *)
