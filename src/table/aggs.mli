(** Aggregates per group, kept incrementally.

    Each aggregated column has a slot. Per (group, slot): the sum and count
    of non-[nan] values, the weight and weighted sum, the min and max; per
    group, its last (highest) row. A row caches the values it contributed,
    so it can be taken out of its old groups after the caller has already
    overwritten it in the source.

    Sums are undone by subtraction; min, max and last can't be. When the
    extreme row leaves, the group is marked dirty and {!settle} recomputes
    them from its rows when next read. *)

type t

val create : Schema.column array -> t

val configure : t -> Schema.agg option array -> unit
(** One aggregate (or none) per column. Drops every value: re-add rows.
    @raise Invalid_argument for [Sum], [Mean], [Min], [Max] or a non-numeric
    [Wmean] on a text column ([Count] and [Last] fit any). *)

val agg : t -> int -> Schema.agg option

val columns : t -> int array
(** The aggregated columns, in order. *)

val iter_inputs : t -> (int -> unit) -> unit
(** The columns aggregates read: aggregated ones and weights. *)

val reserve : t -> rows:int -> groups:int -> unit
val clear : t -> int -> unit
(** Group [g] back to no rows. *)

(** {2 Rows in and out} *)

val take : t -> Source.t -> int -> unit
(** Cache row [r]'s current values, before adding it. *)

val add : t -> int -> int -> unit
(** [add t r g]: row [r] (taken) into group [g]. *)

val remove : t -> int -> int -> unit

(** {2 Reading} *)

val dirty : t -> int -> bool

val settle : t -> int -> ((int -> unit) -> unit) -> unit
(** [settle t g iter]: recompute [g]'s min, max and last from its rows,
    which [iter f] calls [f] on. *)

val value : t -> Source.t -> group:int -> col:int -> count:int -> float
(** A settled group's aggregate for a column ([count]: its passing rows);
    [nan] when there is none or no value. *)

val last : t -> int -> int
(** A settled group's last row, -1 if empty. *)
