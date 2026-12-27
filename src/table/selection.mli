@@ portable

(** The selection and the current row, held by entry rather than by
    position, so they stay on their rows when the table re-sorts or
    filters. Header entries are dropped when the table regroups
    ({!Datatable.group_epoch}). Rows are visible positions and columns
    display positions in a {!Layout}. *)

type t

val create : unit -> t

val select_rows : t -> Datatable.t -> int -> int -> unit
(** Whole rows, from one visible position to another. *)

val select_cells : t -> Datatable.t -> Layout.t -> row_a:int -> col_a:int -> row_b:int -> col_b:int -> unit
val clear : t -> unit

val set_current : t -> Datatable.t -> int -> unit
(** The current row, by visible position ([-1] for none). *)

val current : t -> Datatable.t -> int
(** Its visible position, -1 if none, hidden or regrouped away. *)

val spans : t -> Datatable.t -> Layout.t -> (int * int * int * int) list
(** Each range now, as (first row, last row, first display column, last).
    A range with a hidden corner is left out. Once per frame, then {!mem}. *)

val mem : (int * int * int * int) list -> row:int -> col:int -> bool

val chosen : t -> Datatable.t -> Layout.t -> int list * int array
(** The rows and schema columns any range touches, in display order: what
    {!Export.table} exports for a selection. *)
