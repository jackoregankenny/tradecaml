@@ portable

(** Saved views as plain text.

    One line per setting, tab-separated, naming columns by name (tabs, line
    breaks and backslashes escaped):
    {v
    view	1
    column	<name>	<width>	-|left|right	shown|hidden     (in column order)
    search	<words>
    sort	<name>	asc|desc
    group	<name>
    agg	<name>	sum|mean|min|max|count|last|wmean [<weight>]
    filter	<name>	eq|lt|gt|between|oneof|is|anyof|contains	<args…>
    v}
    Floats are written so they read back exactly ({!exact}). Reading skips
    any line naming an unknown column, any setting that doesn't fit its
    column, and any line it doesn't understand. *)

val save : ?layout:Layout.t -> Datatable.t -> string
(** The table's {!Datatable.view}, and the layout's columns if given. *)

val restore : ?layout:Layout.t -> Datatable.t -> string -> unit
(** Replace the view (one rebuild) and, if given, the layout of the columns
    the text names; the others keep theirs and go after.
    @raise Invalid_argument if the first line isn't [view 1]. *)

val exact : float -> string
(** Shortest decimal that reads back as the same float, else a hex literal. *)
