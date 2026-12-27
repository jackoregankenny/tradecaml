@@ portable

(** Columnar time series with O(log n) range extrema.

    x values must be non-decreasing. A min/max pyramid over y is maintained
    incrementally, so appends and edits cost O(log n) and never rebuild. *)

type t : mutable_data

val create : unit -> t
val of_arrays : Float.Array.t -> Float.Array.t -> t

val indexed : unit -> t @@ nonportable
(** A series whose x is its index: point [i] has x = [i]. Every indexed
    series shares one growing x column, so they cost only their y values.
    Create and use indexed series on one domain.
    {!append} must then be given x = [length t]. *)

val length : t -> int

val version : t -> int
(** Incremented on every mutation. *)

val min_edit_since : t -> int -> int
(** [min_edit_since t v] is the lowest index appended or edited after
    version [v], as an index now: [max_int] when nothing changed, [0] when
    more than 64 mutations happened, the version is in the future or
    the sign changed (callers should then assume everything changed). {!front} isn't reported: compare {!origin}. *)

val origin : t -> int
(** Physical position of point 0 (see {!Column}). *)

val x : t -> int -> float
val y : t -> int -> float
val first_x : t -> float
val last_x : t -> float
val last_y : t -> float

val append : t -> float -> float -> unit
(** @raise Invalid_argument if x is NaN or smaller than the last x. *)

val set_y : t -> int -> float -> unit

val reserve : t -> int -> unit
(** Indexed series only: make room for [n] values, for writing straight
    into {!unsafe_ys} before a {!commit}. Negative [n] raises [Invalid_argument]. *)

val commit : t -> from:int -> len:int -> unit
(** Indexed series only: values from index [from] were written through
    {!unsafe_ys} and the series is now [len] long. Rebuilds the affected
    summaries in bulk and records one edit at [from]. Raises [Invalid_argument]
    unless [0 <= from <= length t <= len] and any growth has been reserved. *)

val front : t -> int -> unit
(** Indexed series only: [k] new points in front. Write indices [\[0, k)]
    through {!unsafe_ys}, then call {!touched}. Negative [k] or length overflow
    raises [Invalid_argument]. *)

val touched : t -> int -> int -> unit
(** Values at indices [\[a, b)] were written through {!unsafe_ys}: update
    their summaries and record one edit. Raises [Invalid_argument] unless
    [0 <= a <= b <= length t]. *)

val set_last : t -> float -> unit

(** Accumulator for {!minmax}; a float-only record, so updates never allocate. *)
type range = Pyramid.range = { mutable lo : float; mutable hi : float }

val range : unit -> range

val minmax : t -> int -> int -> range -> unit
(** [minmax t i j r] sets [r] to the extrema of y over indices [\[i, j)],
    clipped to the series, skipping NaN. Empty ranges give [lo = infinity], [hi = neg_infinity]. *)

val minmax_group : t -> int -> int -> range -> unit
(** [minmax_group t i bits r] is [minmax t i (i + 2^bits) r], in one read
    when the range is aligned with the series' pyramid. The upper endpoint
    is clipped before addition. Raises [Invalid_argument] unless [2^bits]
    is a representable positive int. *)

val lower_bound : t -> float# -> int -> int -> int
(** First index in [\[lo, hi)] with x >= v, or [hi]. [v] is unboxed so
    that passing it doesn't allocate. Raises [Invalid_argument] unless
    [0 <= lo <= hi <= length t]. *)

val upper_bound : t -> float# -> int -> int -> int
(** First index in [\[lo, hi)] with x > v, or [hi]. Same range check as {!lower_bound}. *)

val nearest : t -> float -> int
(** Index of the point whose x is closest to [v]; [-1] when empty. *)

val footprint : t -> int
(** Bytes of storage held (excluding a shared index column). *)

(** {2 Unsafe access for hot loops}

    The backing columns. Only indices below [length t] are meaningful. *)

val unsafe_xs : t -> Column.t
val unsafe_ys : t -> Column.t
