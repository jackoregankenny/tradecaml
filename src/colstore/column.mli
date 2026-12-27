@@ stateless

(** A growable float column stored in fixed-size chunks.

    Growing at either end allocates new chunks and never moves existing
    values, so appending costs no copies and putting history in front costs
    only the new values. Reads go through one extra indirection.

    A value has a {e physical} position that never changes, possibly
    negative, and a {e logical} index counted from the column's current
    front: physical = logical + {!origin}. Anything pinned to physical
    positions (summaries, merged candle groups) stays valid when older
    values are added. *)

type t : mutable_data

val create : ?bits:int -> unit -> t
(** Chunks of [2^bits] values (default 12: 4096). Raises [Invalid_argument] if
    [bits] is negative or the size exceeds [Sys.max_floatarray_length]. *)

val get : t -> int -> float
(** By logical index, unchecked: the position must have been reserved. *)

val set : t -> int -> float -> unit
val raw : t -> int -> float
(** By physical position, unchecked. *)

val raw_set : t -> int -> float -> unit

val chunk : t -> int -> Float.Array.t
(** The chunk holding a physical position, for reading a range in tight
    loops: the position is at {!offset} in it, and it holds {!chunk_size}
    values. *)

val offset : t -> int -> int
val chunk_size : t -> int

val reserve : t -> int -> unit
(** Make logical indices [\[0, n)] writable. Those never written read as 0. Negative [n] raises [Invalid_argument]. *)

val reserve_raw : t -> int -> int -> unit
(** Make physical positions [\[a, b)] writable. The directory spans
    all reserved chunk ids. Raises [Invalid_argument] if it cannot fit in an array. *)

val prepend : t -> int -> unit
(** Move the front [k] values earlier: every logical index grows by [k], and
    the new indices [\[0, k)] are writable. Negative [k] or origin underflow
    raises [Invalid_argument]. *)

val origin : t -> int
val footprint : t -> int
(** Bytes held. *)
