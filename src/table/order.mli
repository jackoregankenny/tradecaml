@@ portable

(** The display order of entries.

    Entries sort by the grouping keys, outermost first; then by the sort
    keys; then by source index (reversed newest-first), which makes the
    sort stable. A group header compares as smaller than everything that
    shares its key path, so it comes first and a group's subtree is one
    contiguous run. A level is ascending unless the sort names its column,
    which then gives the direction. *)

type t

val create : Schema.column array -> newest:bool -> t

val set_sort : t -> (int * Schema.dir) list -> unit
val sort : t -> (int * Schema.dir) list
val set_groups : t -> int list -> unit
val groups : t -> int list

val level_fields : t -> Schema.field array
(** The grouping levels' fields, for {!Groups.reset}. *)

val iter_inputs : t -> (int -> unit) -> unit

val compare : t -> Source.t -> Groups.t -> int -> int -> int
(** Two entries (rows [>= 0], headers [-1 - g]). *)
