(** A sequence of entries split into blocks, with visibility (internal).

    Entries are ints: [e >= 0] a source row, [e < 0] the header of group
    [-1 - e]. Every entry is marked visible or not; a Fenwick tree over the
    blocks' visible counts maps a visible position to its entry in
    O(log blocks + block size), and back. Inserting into a full block
    splits it; an emptied block is dropped. The caller keeps the order
    (it does the binary search), so no comparison closure is needed and
    every operation here is [[@zero_alloc]] outside growth. *)

type t : mutable_data

val create : unit -> t
val clear : t -> unit
val length : t -> int
val visible : t -> int

val ensure : t -> rows:int -> groups:int -> unit
(** Room for row entries [\[0, rows)] and group headers [\[0, groups)]. *)

val mem : t -> int -> bool

val is_visible : t -> int -> bool
val nblocks : t -> int

val block_count : t -> int -> int
(** Entries in the [k]th block in order. *)

val get : t -> int -> int -> int
(** [get t k i]: the [i]th entry of the [k]th block. *)

val insert : t -> int -> int -> int -> bool -> unit
(** [insert t k i e vis]: put [e] at index [i] of the [k]th block
    ([k = nblocks] with [i = 0] appends a block). *)

val remove : t -> int -> unit
val set_visible : t -> int -> bool -> unit

val cap : int
(** Entries per block at most. *)

val locate : t -> int -> int
(** [locate t e]: [k * cap + i], the block (in order) and index of a
    present entry. *)

val position : t -> int -> int
(** Visible position of a visible entry: visible entries before it. *)

val nth : t -> int -> int
(** The entry at a visible position. *)

val load : t -> int array -> int -> (int -> bool) -> unit
(** Replace everything with the first [n] entries of the array, in order,
    their visibility given by the function (a slow path). *)

val recount : t -> (int -> bool) -> unit
(** Re-mark every entry's visibility (a slow path, O(entries)). *)
