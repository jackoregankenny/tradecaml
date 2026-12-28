@@ portable

(** Your profit over time, with quick answers about any stretch of it.

    Each row is one moment: the time, and your profit so far. Split the profit
    into parts if you like. They can be the four that {!Ledger} keeps, or one for
    each strategy.

    {[
      (* Two strategies. The numbers are profit so far, not changes. *)
      let t = Curve.create ~parts:2 in
      Curve.record t ~time:0. [| 0.; 0. |];
      Curve.record t ~time:1. [| 5.; 1. |];
      Curve.record t ~time:2. [| 2.; 2. |];
      Curve.record t ~time:3. [| 4.; 3. |];
      let #{ drop; peak; trough; back } : Curve.fall = Curve.worst_fall t ~first:0 ~last:3 in
      (* Down 2 from row 1 to row 2, and back at row 3. *)
      assert (Float_u.to_float drop = 2. && peak = 1 && trough = 2 && back = 3)
    ]}

    Rows and parts count from zero. A stretch is the rows from [first] to [last],
    both included. What came before [first] doesn't count, so a stretch that
    starts halfway down a fall measures only the rest of it. Record a row
    of zeros first, or whatever you had made by the first row is left out.

    Count money in cents or ticks. Whole numbers subtract exactly when both
    numbers and their difference are within ±2{^53}.
    Only growth allocates, and rows already recorded never change. *)

type t : mutable_data

val create : parts:int -> t
(** No rows yet. O(parts).
    @raise Invalid_argument unless [1 <= parts <= 255]. *)

val parts : t -> int

val record : t -> time:float -> float array -> unit [@@zero_alloc]
(** Add a row: the time in seconds and each part's profit {e so far}. Their sum,
    added in order, is the row's {!total}. The array can be used again.
    O(parts + log n) amortised.
    @raise Invalid_argument, changing nothing, for the wrong number of parts, a part or
    total that is NaN or beyond 1e100 either way, a time that isn't finite or is before the
    last row's, or a full curve. *)

val length : t -> int
(** Rows, up to [max_int] (2{^31} - 1 in the browser), subject to memory. *)

val time : t -> int -> float# [@@zero_alloc]
val total : t -> int -> float# [@@zero_alloc]
(** The profit so far at this row. O(1).
    @raise Invalid_argument if there is no such row. *)

val part : t -> part:int -> int -> float# [@@zero_alloc]
(** One part of it. O(1).
    @raise Invalid_argument if there is no such part or row. *)

val row_at : t -> time:float -> int [@@zero_alloc]
(** The last row at or before this time, or [-1]. O(log n).
    @raise Invalid_argument for NaN. *)

(** {2 Any stretch}

    These raise [Invalid_argument] unless [0 <= first <= last < length]. *)

type range = #{ low : float#; high : float# }

val range : t -> first:int -> last:int -> range [@@zero_alloc]
(** The lowest and highest total. O(log n). *)

type fall = #{ drop : float#; peak : int; trough : int; back : int }
(** From the row [peak] down to the row [trough] is a fall of [drop]. [back] is the
    first row after that where the total is at least what it was at [peak], or
    [-1] if the stretch ends first. *)

val worst_fall : t -> first:int -> last:int -> fall [@@zero_alloc]
(** The biggest fall from any high to any later low, often called the maximum
    drawdown. O(log n).

    If several are equally big, this is the one that got there first, and [peak]
    is the last row at its high. If the total never falls, [drop] is 0 and
    the three rows are [first]. *)

type spell = #{ from : int; until : int; over : bool }
(** [from] is the last row at a high. [until] is the first row back at that high or above
    it, and every row between them is below. If the stretch ends first, [until] is [last]
    and [over] is false. *)

val longest_below : t -> first:int -> last:int -> spell [@@zero_alloc]
(** The longest time spent below an earlier high, measured by the clock and not in
    rows. It needn't hold the biggest fall. O(log{^2} n).

    If several are equally long, this is the first. If the total never falls,
    [from] and [until] are [first] and [over] is true. *)
