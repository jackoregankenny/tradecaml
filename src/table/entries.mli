@@ portable

(** The table's entries in display order, each visible or hidden.

    An entry is an int: [e >= 0] a source row, [e < 0] the header of group
    [-1 - e]. The caller decides the order (it binary-searches with
    {!blocks}, {!block_length} and {!get}, then calls {!insert}), so no
    comparison closure is needed and every operation below is
    [[@zero_alloc]] outside growth.

    Entries are kept in blocks of at most [b] (64 in a table), and a
    Fenwick tree over the blocks' visible counts turns a visible position
    into an entry ({!nth}) and back ({!position}) in O(log blocks + b).
    Each entry remembers its block, so it can be found and removed without
    comparing anything.

    Costs: {!insert} and {!remove} are O(b), plus O(n / b) on the one in
    about [b / 2] that splits a block or drops an empty one (the block
    order is an array and the tree is rebuilt). Blocks never merge: a
    {!load} packs them again. *)

type t : mutable_data

val create : block:int -> t
(** [block >= 4] entries per block. *)

val reserve : t -> rows:int -> groups:int -> unit
(** Room for row entries [\[0, rows)] and headers of groups [\[0, groups)]. *)

val visible : t -> int
val mem : t -> int -> bool
val is_visible : t -> int -> bool

(** {2 Placing} *)

val blocks : t -> int
val block_length : t -> int -> int

val get : t -> int -> int -> int
(** [get t k i]: the [i]th entry of the [k]th block in order. *)

val insert : t -> int -> int -> int -> unit
(** [insert t k i e]: put absent [e], hidden, at index [i] of block [k]
    ([k = 0, i = 0] when empty; [i = block_length k] appends to it). *)

val remove : t -> int -> unit
val set_visible : t -> int -> bool -> unit

(** {2 Visible positions} *)

val nth : t -> int -> int
(** The entry at a visible position. *)

val fill : t -> int -> int array -> int
(** [fill t n buf]: the visible entries from position [n] into [buf], as
    many as fit; how many. One descent, then a walk. *)

val position : t -> int -> int
(** A visible entry's position. *)

(** {2 Slow paths} *)

val iter_after : t -> int -> (int -> bool) -> unit
(** [iter_after t e f]: [f] on the entries after [e], in order, until it
    returns false. *)

val to_array : t -> int array

val init_rows : t -> newest:bool -> int -> unit
(** Populate a fresh table with all rows visible, in forward or reverse order. *)

val load : t -> int array -> unit
(** Replace the order with this one (the same or new entries); each entry
    keeps the visibility it last had. *)

val recount_rows : t -> int array -> unit
(** For entries consisting of rows [0..n-1] only, copy their visibility flags by row id. *)

val recount : t -> (int -> bool) -> unit
(** Re-mark every entry's visibility. *)
