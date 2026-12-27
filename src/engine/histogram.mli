@@ portable

(** Histogram bars for an indexed series (such as the MACD histogram),
    aligned with the candles.

    One bar per candle group of [group] bars (a power of two; see
    {!Candles.group}), holding the group's most extreme value and drawn from
    the zero line. Output uses {!Candles}' rectangle layout, with kind
    {!Candles.kind_vol_up} for values [>= 0] and {!Candles.kind_vol_down}
    below. *)

type out : mutable_data

val out : unit -> out

val compute : Series.t -> View.t -> View.rect -> group:int -> origin:int -> out -> unit

(** @raise Invalid_argument unless [group] is a positive power of two. *)

val rects : out -> Float.Array.t
val length : out -> int
(** Number of rectangles in {!rects}. *)
