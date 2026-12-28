@@ portable

(** Which bar of a chart a value belongs in.

    {[
      let spread = Axis.linear ~lo:0. ~hi:10. ~bins:20 in
      assert (Axis.bin spread 3.2 = 6);
      assert (Axis.label spread 6 = "3 – 3.5")
    ]} *)

type t : immutable_data

(** Each constructor takes O(bins) time and space. One to 255 bars.
    Invalid sizes, ranges and cuts raise [Invalid_argument]. *)

val linear : lo:float -> hi:float -> bins:int -> t
(** [bins] equal bars from [lo] to [hi], both finite, [lo < hi]. Each bar
    holds its lower edge and not its upper one. Values outside go in the
    first or last bar. If rounding puts two edges at the same value,
    the bar between them is empty. *)

val cuts : float array -> t
(** Uneven bars, cut at these finite, increasing values: [cuts [| 0.; 1.; 5. |]]
    has four, below 0, 0 to 1, 1 to 5, and 5 or more. Copies the array. *)

val names : string array -> t
(** A bar for each name, such as a symbol or a side. Its number is its
    position in the array, copied here. *)

val bins : t -> int
(** Number of bars. O(1). *)

val bin : t -> float -> int
(** The bar a value falls in, [-1] for NaN. O(1) for {!linear}, O(log bins)
    for {!cuts}. With {!names} the value is the bar's number, and anything
    else gives [-1]. O(1) for names. *)

val low : t -> int -> float
val high : t -> int -> float
(** A bar's edges. The ends of {!cuts} are infinite. A name's are its number
    and the next. O(1). Raises [Invalid_argument] for a bar that isn't there. *)

val label : t -> int -> string
(** A bar's name or range, for a tooltip. O(label length). Allocates.
    Raises [Invalid_argument] for a bar that isn't there. *)
