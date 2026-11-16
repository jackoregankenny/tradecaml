(** Saved views as plain text.

    One line per setting, tab-separated, naming columns by name (tabs, line
    breaks and backslashes escaped):
    {v
    view	1
    column	<name>	<width>	-|left|right	shown|hidden     (in column order)
    sort	<name>	asc|desc
    group	<name>
    agg	<name>	sum|mean|min|max|count|last|wmean [<weight>]
    filter	<name>	eq|lt|gt|between|oneof|is|anyof|contains	<args…>
    v}
    Floats are written so they read back exactly ({!Exact}). Reading skips
    any line naming an unknown column, any setting that doesn't fit its
    column, and any line it doesn't understand. *)

type view = {
  columns : (int * int * Schema.pin * bool) list;  (** column, width, pin, hidden *)
  sort : (int * Schema.dir) list;
  groups : int list;
  aggs : (int * Schema.agg) list;
  filters : (int * Schema.pred) list;
}

val to_string : Schema.column array -> view -> string
val of_string : Schema.column array -> string -> view
