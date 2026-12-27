@@ portable

(** A table as TSV or CSV text.

    These are data exports. Both formats preserve leading [=], [+], [-]
    and [@], including in column names. Spreadsheet applications may
    interpret such fields as formulas even in quoted CSV. Import untrusted
    fields explicitly as text or sanitize them before spreadsheet use. *)

type format = Tsv | Csv

val table : ?rows:int list -> cols:int array -> Datatable.t -> format -> string
(** Column names, then the rows at these visible positions (default all,
    followed by a ["Total"] line when there are aggregates), in these
    schema columns, numbers without thousands separators. For the display
    order pass {!Layout.display}; for a selection, {!Selection.chosen}. *)

val lines : format -> string array list -> string
(** Rows of cells, quoted (CSV) or with tabs and breaks blanked (TSV). *)
