@@ portable

(** Order-book depth over time, for a liquidity heatmap.

    One column per bar holds the resting size at every price tick of a fixed
    grid, as a byte on a log scale, merged into levels of [2^k] bars (the
    largest size at each price) pinned to the bars' physical positions, like
    {!Candles}' levels.

    Without a level-2 feed, depth is synthesised from the bar path: a
    background book thinning away from the price, walls (large resting
    orders, often at round prices) that sit, get pulled, or fade once price
    trades through them, and a few large prints per bar. It's deterministic
    for a seed and follows the bars incrementally. Only the last {!cap} bars
    get depth. *)

type t : mutable_data

val cap : int
val create : ?seed:int -> unit -> t

val sync : t -> Bars.t -> unit
(** Bring the columns up to date: an appended bar costs one column, a live
    tick redoes the last one, history in front costs its own columns. A price
    leaving the grid or at least {!cap} new bars rebuilds everything
    ({!epoch} changes). Smaller appends retire expired columns from the
    visible range without releasing their backing storage. Missing closes
    use the grid centre for depth and outlying closes use the nearest edge. *)

val epoch : t -> int
val changed : t -> int
(** First bar whose column the last {!sync} changed at the end, or [max_int]. *)

val front : t -> int
(** When the last {!sync} added history in front: the physical position of
    the previous first bar. When columns expire, the new first position.
    Its merged groups changed. Otherwise [max_int]. *)

val origin : t -> int
(** {!Bars.origin} at the last sync: group [j] of level [k] holds bars whose
    physical position [i + origin] is in [\[j * 2^k, (j + 1) * 2^k)]. *)

val first : t -> int
(** First bar with a column; columns cover [\[first, length)]. *)

val length : t -> int

val rows : t -> int
val tick : t -> float
val row0 : t -> int
(** Grid row [r] holds prices in [\[(row0 + r) * tick, (row0 + r + 1) * tick)]. *)

val prepare : t -> int -> unit
(** Build level [k] up to the last bar. Levels require [0 <= k < Sys.int_size - 1].
    Invalid levels and group indices outside {!entries} raise [Invalid_argument]. *)

val entries : t -> int -> int * int
(** Valid groups [\[a, b)] of level [k], after {!prepare}. *)

val column : t -> k:int -> j:int -> Bytes.t * int
(** Group [j] of level [k]: [rows] bytes from the returned offset, the
    largest size per row over the group's bars, 0..255. Builds the level. *)

val depth : t -> int -> int -> float
(** Size at bar [i], grid row [r], in [\[0, 1\]]. *)

val trades_per : int
val trade_price : t -> int -> int -> float
val trade_size : t -> int -> int -> float
val trade_buy : t -> int -> int -> bool
(** The [m]th large print of bar [i] ([0 <= m < trades_per]).
    @raise Invalid_argument for an invalid print or a bar outside [\[first,length)]. *)
