@@ portable

(** Where and whether each column is shown.

    Columns are always named by their index in the schema; the layout only
    orders them, sizes them, pins them to an edge and hides them. *)

type t

val create : Schema.column array -> t

val display : t -> int array
(** The shown columns, left to right: left-pinned, then unpinned, then
    right-pinned, each group in {!order}. A fresh array. *)

val shown : t -> int -> int
(** A column's position in {!display}, -1 if hidden. *)

val order : t -> int array
(** Every column, hidden ones included. A fresh array. *)

val move : t -> col:int -> to_:int -> unit
(** Move a column to position [to_] of {!order}, clamped to either end.
    @raise Invalid_argument for an unknown column, without changing the order. *)

val reorder : t -> int list -> unit
(** These columns first, in this order; the rest after, as they were.
    @raise Invalid_argument for an unknown column, without changing the order. *)

val width : t -> int -> int
val set_width : t -> col:int -> int -> unit
val pin : t -> int -> Schema.pin
val set_pin : t -> col:int -> Schema.pin -> unit
val hidden : t -> int -> bool
val set_hidden : t -> col:int -> bool -> unit
