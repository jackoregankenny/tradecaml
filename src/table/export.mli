(** A table as TSV or CSV text. *)

type format = Tsv | Csv

val table : ?rows:int list -> cols:int array -> Datatable.t -> format -> string
(** Column names, then the rows at these visible positions (default all,
    followed by a ["Total"] line when there are aggregates), in these
    schema columns, numbers without thousands separators. For the display
    order pass {!Layout.display}; for a selection, {!Selection.chosen}. *)

val lines : format -> string array list -> string
(** Rows of cells, quoted (CSV) or with tabs and breaks blanked (TSV). *)
