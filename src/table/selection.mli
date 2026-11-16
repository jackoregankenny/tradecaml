(** Selected ranges, held by entry and column rather than by position, so
    a range stays on the same rows when the table re-sorts. *)

type t

val create : unit -> t

val add : t -> int -> int -> int -> int -> unit
(** [add t ea eb ca cb]: the rows from entry [ea] to entry [eb], columns
    [ca] to [cb] (schema indices; -1, -1 for whole rows). *)

val clear : t -> unit

val spans : t -> find:(int -> int) -> shown:(int -> int) -> width:int -> (int * int * int * int) list
(** Each range now, as (first row, last row, first display column, last),
    given entry positions ([find], -1 hidden) and display positions of
    columns ([shown], -1 hidden) over [width] shown columns. A range with a
    hidden corner is left out. *)
