@@ portable

(** The group tree.

    Group 0 is the whole table. A group at level [l >= 1] holds the rows
    whose first [l] level keys equal its key path; it is found from
    (parent, key) in an open-addressing table. Groups are never deleted:
    an emptied group keeps its id, and whether it is collapsed, until
    {!reset}, so a group that empties and fills again is the same group. *)

type t

val create : Source.t -> t

val reset : t -> Schema.field array -> unit
(** Group by these fields, outermost first. Only group 0 remains. *)

val levels : t -> int
val count : t -> int
(** Groups made so far, group 0 included. *)

val child : t -> int -> int -> int
(** [child t g r]: the group under [g] holding row [r]'s key at the next
    level, made if new. *)

val parent : t -> int -> int
val level : t -> int -> int

val ancestor : t -> int -> int -> int
(** [ancestor t g l]: [g]'s ancestor at level [l <= level g]. *)

val key_num : t -> int -> float
(** The key of a group on a numeric level. *)

val key_str : t -> int -> string
(** The key of a group on a text level. *)

(** {2 Membership}

    Members are all the rows in a group; passing ones are those that pass
    the filters. Each returns whether the group crossed zero, which is
    when its header appears or disappears. *)

val join : t -> int -> bool
val leave : t -> int -> bool
val pass_in : t -> int -> bool
val pass_out : t -> int -> bool
val passing : t -> int -> int
val clear_passing : t -> unit

(** {2 State} *)

val collapsed : t -> int -> bool
val set_collapsed : t -> int -> bool -> unit

val hidden : t -> int -> bool
(** The group or one of its ancestors is collapsed. *)

val version : t -> int -> int
val touch : t -> int -> unit
(** Give the group a new version (its aggregates or state changed). *)
