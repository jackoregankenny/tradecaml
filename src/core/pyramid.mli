(** Min/max pyramid over a {!Column}, pinned to its physical positions, so
    it can be extended from either end at the cost of the new values. *)

type t

val create : unit -> t

(** Accumulator; a float-only record, so updates never allocate. *)
type range = { mutable lo : float; mutable hi : float }

val range : unit -> range

val touch : t -> Column.t -> lo:int -> hi:int -> int -> int -> unit
(** [touch t ys ~lo ~hi a b]: positions [\[a, b)] of a column now extending
    over [\[lo, hi)] were written. O((b - a) / block + log n). *)

val minmax : t -> Column.t -> int -> int -> range -> unit
(** Extrema over physical positions [\[i, j)], which must lie in the column.
    NaN is skipped; an empty result is (infinity, neg_infinity). *)

val footprint : t -> int
