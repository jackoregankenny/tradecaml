(** Where a table's rows come from.

    A source holds {e fields}: numeric fields are {!Column.t}s and text
    fields are string arrays, read by row index. There are no row objects:
    a 100,000-row source costs its columns and nothing else. Missing
    numbers read as [nan] and missing text as [""].

    Three kinds:
    - {!of_columns}: columns the caller owns and writes; it sets the
      length when it has written new rows.
    - {!log}: storage the source owns, grown one row at a time by
      {!add_row}, for anything append-only (tape, fills, logs, news).
    - {!windowed}: for tables too big to hold. Only a bounded cache of
      rows is kept; the table asks for rows [i..j] through [request] and
      the answer arrives later through {!set_num} and {!set_text}. *)

type t

val of_columns : nums:Column.t array -> texts:string array array -> length:int -> t
(** The caller keeps writing the columns. Text arrays must be at least
    [length] long; grow them with {!set_texts}. *)

val log : nums:int -> texts:int -> unit -> t
(** Empty owned storage with [nums] numeric and [texts] text fields. *)

val windowed :
  nums:int -> texts:int -> ?cache:int -> length:int -> request:(lo:int -> hi:int -> unit) -> unit -> t
(** [cache] rows are held (rounded up to a power of two, default 4096);
    row [r] lives in slot [r mod cache], so a later row evicts an earlier
    one. [request ~lo ~hi] asks for rows [\[lo, hi)]; it may answer now or
    later, in any order, by writing the rows. *)

val length : t -> int
val set_length : t -> int -> unit
val nums : t -> int
val texts : t -> int
val is_windowed : t -> bool

val num : t -> int -> int -> float
(** [num s field row]. *)

val text : t -> int -> int -> string
(** [text s field row]. *)

val set_num : t -> row:int -> field:int -> float -> unit
val set_text : t -> row:int -> field:int -> string -> unit
(** Write a field. For {!of_columns} the row must have been reserved in
    the column (or be inside the text array); a windowed source takes the
    row into its cache, evicting what was in the slot. *)

val set_texts : t -> int -> string array -> unit
(** Replace a text field's array, e.g. with a longer one. *)

val add_row : t -> int
(** {!log} only: a new row at the end, all [nan] and [""], and its index. *)

(** {2 Windowed}

    The table drives these; a caller only answers requests. *)

val present : t -> int -> bool
(** Whether a row's data is held (always true for the other kinds). *)

val stamp : t -> int -> int
(** Changes whenever a windowed row is (re)written; 0 for the other kinds. *)

val want : t -> lo:int -> hi:int -> unit
(** Request the rows of [\[lo, hi)] that are neither held nor already
    asked for, as one span. A no-op for the other kinds. *)

val invalidate : t -> unit
(** Drop the cache and forget outstanding requests (the query changed). *)

val serve : t -> from:t -> lo:int -> hi:int -> unit
(** The in-memory implementation: answer [\[lo, hi)] from another source.
    Tests queue the requests and serve them later to model latency. *)
