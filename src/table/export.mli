(** Rows of cells as TSV or CSV text. *)

val lines : csv:bool -> string array list -> string
(** One line per row. CSV quotes a field holding a comma, a quote or a line
    break (doubling quotes); TSV turns tabs and line breaks into spaces. *)
