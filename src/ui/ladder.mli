@@ portable

(** A headless price ladder. Layout changes take effect immediately.
    Call {!sync} before drawing to refresh quantities and row versions.
    All prices are integer ticks. All quantities are integer lots, summed
    with saturation at [max_int] (2{^31} - 1 in JavaScript).

    {[
      let book = Md.Depth.create () in
      let ladder = Ladder.create ~rows:5 book in
      Md.Depth.set book ~side:Bid ~price:100 ~size:3;
      Ladder.recentre ladder;
      Ladder.sync ladder;
      assert (Ladder.price ladder 2 = 100 && Ladder.bid ladder 2 = 3)
    ]}

    Operations cost O(1) unless stated otherwise. All row readers raise
    [Invalid_argument] outside [0 .. rows - 1]. *)

type t : mutable_data
type centre = Manual | Follow of { margin : int }

val create : ?rows:int -> ?group:int -> ?traded:Micro.At_price.t -> Md.Depth.t -> t
(** Initially centred, synced and in [Manual], with 60 rows of one tick
    by default. O(rows * group). Without [traded], both trade columns
    stay zero. Here and on resize, [rows] and [group] must be positive,
    [rows <= Sys.max_array_length] and [rows * group <= max_int lsr 2],
    else [Invalid_argument]. *)

val rows : t -> int
val set_rows : t -> int -> unit
(** Keep the middle group. O(rows) when growing beyond the previous
    maximum. Storage is retained for that many rows. *)

val group : t -> int
val set_group : t -> int -> unit
(** Ticks per row. Keep the low tick of the old middle row in the new
    middle row, subject to the scroll limits. *)

val centre : t -> centre
val set_centre : t -> centre -> unit
(** [Follow] recentres on sync if either best price lies outside the
    window or in the first or last [margin] rows. Zero waits for an exit.
    [Invalid_argument] for a negative margin. *)

val scroll : t -> int -> unit
(** Switch to [Manual] and shift by this many rows (positive towards
    higher prices). Clamp the middle row's low tick to ±[max_int lsr 1]. *)

val recentre : t -> unit
(** Put the midpoint rounded down in row [rows / 2], keeping the mode.
    Use both best prices even when crossed, the sole best for a one-sided
    book. An empty book leaves the window in place (initially around 0).
    A wide spread can leave both best prices off screen. *)

val sync : t -> unit [@@zero_alloc]
(** Refresh from the current book, traded volume and own orders. Call
    before a full source version cycle. Scans only visible changed ranges,
    plus cumulative changes and an O(rows) check if the maximum shrinks.
    O(rows * group) worst case on fixed-width ints, plus the ticks from
    the best price to the window when it is off screen. Sparse price lookups
    use binary search, bounded by the key width. *)

val price : t -> int -> int
(** Lowest tick of the row. Row 0 has the highest prices. Each row covers
    [[k * group, (k + 1) * group)] for integer k, also below zero. *)

val row_of : t -> int -> int
(** Row containing the given tick, or [-1] off screen. *)

val bid : t -> int -> int
val ask : t -> int -> int
(** Resting lots. Both may be positive even on an uncrossed book. *)

val bid_cum : t -> int -> int
val ask_cum : t -> int -> int
(** Lots from the best price through this whole row: what must trade
    before the price leaves it. The best price counts even off screen. *)

val bought : t -> int -> int
val sold : t -> int -> int
(** Aggressive buys and sells. Unknown trades appear in neither. *)

val set_own : t -> side:Md.Depth.side -> price:int -> size:int -> unit
(** Replace the user's resting lots at any integer tick. Zero removes.
    Independent of the feed. O(log n) to replace, O(n) to insert
    or remove among n own levels. Storage grows with peak live levels.
    Raises [Invalid_argument] for a negative size. *)

val own_bid : t -> int -> int
val own_ask : t -> int -> int

val max_size : t -> int
(** Largest visible bid or ask, zero on an empty screen. *)

val version_of : t -> int -> int
(** Compare with [<>] between frames. Changes exactly when the price
    or any lot column changes at that row index. May advance several
    times per sync and wraps like an int. Track global bar scale changes
    separately with {!max_size}. *)
