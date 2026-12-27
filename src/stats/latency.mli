@@ portable

(** Fixed-space histogram of non-negative ints in one unit of your choice.
    All operations are O(1) unless stated otherwise. The total count,
    including overflow, is limited to [max_int] (2,147,483,647 in JS).
    Recording and merging raise [Invalid_argument] before exceeding it.

    {[
      let h = Stats.Latency.create ~bits:8 ~limit:1_000_000 in
      Stats.Latency.record h 42;
      Stats.Latency.quantile h 0.99 (* Value 42 *)
    ]} *)

type t : mutable_data

val create : bits:int -> limit:int -> t
(** [2^bits] buckets per doubling, exact below [2^(bits+1)]. Time and
    space O(B) for B buckets, at most [Sys.int_size * 2^bits].
    @raise Invalid_argument unless [1 <= bits <= 16] and [limit >= 0]. *)

val record : t -> int -> unit [@@zero_alloc]
(** Values above [limit] go to {!overflow}.
    @raise Invalid_argument for a negative value. *)

val record_corrected : t -> interval:int -> int -> unit [@@zero_alloc]
(** Record [v], then [v - interval], [v - 2*interval], ... while at
    least [interval]. A probe due every 10 ms that stalls for 100 ms
    misses nine probes. Count their waits too (90 ms down to 10 ms).
    O(1 + v/interval).
    @raise Invalid_argument for [v < 0] or [interval <= 0]. *)

val count : t -> int [@@zero_alloc]
val overflow : t -> int [@@zero_alloc]
(** Number above [limit], included in {!count}, extrema and mean. *)

val min : t -> int option
val max : t -> int option
(** Exact extrema, [None] when empty. *)

val mean : t -> float# [@@zero_alloc]
(** Arithmetic mean from a floating sum of original values, NaN when empty. *)

type quantile = Empty | Value of int | Overflow

val quantile : t -> float -> quantile
(** O(B). Rank [max 1 (ceil (q * count))] from 1, computed in double
    precision. [Overflow] if that sample exceeds [limit]. Otherwise
    [Value v] is the bucket's upper edge, or {!max} if that is less, so a
    tail is never understated: for sample x, [0 <= v - x <= x / 2^bits].
    @raise Invalid_argument unless [0 <= q <= 1]. *)

val iter : t -> f:(lo:int -> hi:int -> count:int -> unit) -> unit
(** O(B). Non-empty in-range buckets in increasing order with inclusive
    limits. Read {!overflow} separately. Do not mutate during iteration. *)

val merge : dst:t -> t -> unit [@@zero_alloc]
(** Add all samples to [dst], O(B).
    @raise Invalid_argument if [bits] or [limit] differ. *)

val clear : t -> unit [@@zero_alloc]
(** Empty in O(B), retaining storage. *)
