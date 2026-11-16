(** When each cell last changed and which way, for a renderer's flash.
    The caller supplies the times, so this keeps no clock. *)

type t

val create : int -> t
(** For this many columns. *)

val record : t -> row:int -> col:int -> dir:int -> float# -> unit
val time : t -> row:int -> col:int -> float
(** [neg_infinity] if the cell never changed. *)

val dir : t -> row:int -> col:int -> int
(** -1, 0 or 1. *)
