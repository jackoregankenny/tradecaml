@@ portable

(** Screen geometry shared by dense row views. All coordinates are device
    pixels, left/top inclusive, right/bottom exclusive. Sizes and scale
    factors are finite and positive unless noted. *)

type field = Own_bid | Bid | Price | Ask | Own_ask | Bought | Sold | Bid_cum | Ask_cum

val ladder : traded:bool -> cumulative:bool -> field array
(** Symmetric around [Price]. Traded lots sit beside the resting side they
    hit: [Sold] left with the bids, [Bought] right with the asks. O(1). *)

val side : field -> Md.Depth.side option
(** The wing containing this column, [None] for price. O(1). *)

val fit : width:float -> field array -> float array
(** Rounded column edges including 0 and [width] (a nonnegative integer).
    O(columns). [fit ~width:500. (ladder ~traded:false ~cumulative:false)]. *)

val edges : scale:float -> width:(int -> int) -> int array -> float array
(** Cumulative widths in display order, rounded after scaling. At least
    four units per column. O(columns) given a constant-time [width]. *)

val column : float array -> float -> int
(** Display position or -1 outside the edges. O(log columns). *)

val rows : height:float -> totals:bool -> float -> int
(** [rows ~height ~totals available] counts whole body rows after reserving
    a header and optional totals line. [available] is a nonnegative surface
    height within [int] range and each row is at least one pixel. O(1). *)

val slot : height:float -> rows:int -> float -> int
(** Body slot at y below a single header of the same height, -1 outside
    the body. [rows] is nonnegative. O(1). *)

type stamp
val stamp : unit -> stamp
val update : stamp -> entry:int -> version:int -> flags:int -> bool [@@zero_alloc]
(** One stamp per screen position. True on first use and whenever any
    input differs from last time, including wrapped versions. [flags]
    encode decorations such as hover or selection. O(1). *)

val shorten : measure:(string -> float) -> width:float -> string -> string
(** Longest prefix (UTF-8 code points) with an ellipsis, or the original
    if it fits. Assumes monotone widths. Empty if even the ellipsis
    doesn't fit. O(log bytes) measurements. *)
