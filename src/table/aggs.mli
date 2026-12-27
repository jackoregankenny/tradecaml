@@ portable

(** Aggregates per group, kept incrementally.

    Each aggregated column has a slot. Per (group, slot): the sum and count
    of non-[nan] values, the weight and weighted sum, the min and max; per
    group, its last (highest) row. A row caches the values it contributed,
    so it can be taken out of its old groups after the caller has already
    overwritten it in the source.

    Sums are compensated, so taking a large value out gives back the small
    ones exactly. Min, max and last are exact until the extreme row leaves
    and nothing at least as extreme replaces it; then the group is
    {!stale}, as it is after more removals than it has rows or after an
    infinite value leaves, and {!settle} recomputes it from its rows. *)

type t

val create : Schema.column array -> t

val configure : t -> Schema.agg option array -> unit
(** One aggregate (or none) per column. Drops every value: re-add rows.
    @raise Invalid_argument for one that doesn't fit ({!Schema.agg_fits}). *)

val agg : t -> int -> Schema.agg option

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

val stale : t -> int -> count:int -> bool
(** Whether group [g], with [count] rows, must be settled before reading
    an aggregate it shows. *)

val settle : t -> int -> ((int -> unit) -> unit) -> unit
(** [settle t g iter]: recompute [g] from its rows, which [iter f] calls
    [f] on. *)

val value : t -> Source.t -> group:int -> col:int -> count:int -> float
(** A settled group's aggregate for a column ([count]: its passing rows);
    [nan] when there is none or no value. *)

val last : t -> int -> int
(** A settled group's last row, -1 if empty. *)
