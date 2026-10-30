(** Min/max pyramid over a growable float column, for O(log n) range
    extrema with O(log n) appends and edits.

    The column is owned by the caller and passed to every call (growing it
    replaces the array). [appended] and [changed] must be called after each
    write so the summaries stay in step. *)

(** Accumulator for {!minmax}; a float-only record, so updates never allocate. *)
type range = { mutable lo : float; mutable hi : float }

val range : unit -> range

type t

val create : unit -> t

val grow : Float.Array.t -> int -> int -> Float.Array.t
(** [grow a used need]: [a], or a copy of its first [used] values with room
    for at least [need] (doubling). *)

val appended : t -> Float.Array.t -> int -> unit
(** [appended t col len]: [col.(len - 1)] was just appended. *)

val changed : t -> Float.Array.t -> int -> unit
(** [changed t col i]: [col.(i)] was overwritten. *)

val rebuild_from : t -> Float.Array.t -> int -> int -> unit
(** [rebuild_from t col len i]: values at [i] and after were rewritten (and
    the column may have grown to [len]); recompute their summaries in bulk. *)

val minmax : t -> Float.Array.t -> int -> int -> int -> range -> unit
(** [minmax t col len i j r] sets [r] to the extrema over indices [\[i, j)],
    skipping NaN. Empty ranges give [lo = infinity], [hi = neg_infinity]. *)

val footprint : t -> int
(** Bytes held by the summaries. *)
