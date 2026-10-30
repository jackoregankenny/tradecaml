(** Small, allocation-light number formatting (no Printf). *)

val fixed : int -> float -> string
(** [fixed d v]: [v] rounded to [d] (0–9) decimals, e.g. [fixed 2 1.005 = "1.01"]. *)

val number : decimals:int -> float -> string
(** {!fixed} with thousands separators. *)

val group : string -> string
val pad2 : int -> string
val zero_pad : int -> int -> string

val compact : float -> string
(** Short magnitude for volumes: ["950"], ["12.3K"], ["4.56M"], ["1.20B"]. *)
