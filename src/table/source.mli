@@ portable

module Checked : sig
  (** Where a table's rows come from.

      A source holds {e fields}: numeric fields are {!Column.t}s and text
      fields are string arrays, read by row index. There are no row objects:
      a 100,000-row source costs its columns and nothing else. Missing
      numbers read as [nan] and missing text as [""]. Rows are only ever
      added; a table cannot remove one.

      Two kinds:
      - {!of_columns}: columns the caller owns and writes; it sets the
        length when it has written new rows.
      - {!log}: storage the source owns, grown one row at a time by
        {!add_row}, for anything append-only (tape, fills, logs, news). *)

  type t

  val of_columns : nums:Column.t array -> texts:string array array -> length:int -> t
  (** The caller keeps writing the columns. Text arrays must be at least
      [length] long; grow them with {!set_texts}. The outer arrays are
      copied. Numeric storage is reserved through [length].
      @raise Invalid_argument for invalid lengths as in {!set_length}. *)

  val log : nums:int -> texts:int -> unit -> t
  (** Empty owned storage with [nums] numeric and [texts] text fields. *)

  val length : t -> int
  val set_length : t -> int -> unit
  (** Extend caller-owned columns, O(fields) plus numeric storage growth.
      @raise Invalid_argument for a log, a decrease, a length above
      [Sys.max_array_length] or a text field shorter than the new length. *)

  val nums : t -> int
  val texts : t -> int

  val num : t -> int -> int -> float
  (** [num s field row]. Reads and writes require an existing field and
      a row in [0 .. length - 1], otherwise they raise [Invalid_argument]. *)

  val text : t -> int -> int -> string
  (** [text s field row]. *)

  val set_num : t -> row:int -> field:int -> float -> unit
  val set_text : t -> row:int -> field:int -> string -> unit
  (** Write an existing field. To append to caller-owned columns, write
      them directly before calling {!set_length}. *)

  val set_texts : t -> int -> string array -> unit
  (** Replace a caller-owned text array.
      @raise Invalid_argument for a log, a missing field or a short array. *)

  val add_row : t -> int
  (** {!log} only: a new row at the end, all [nan] and [""], and its index. *)
end

type t = Checked.t

(** Internal reads for validated schema fields and known rows only. *)
val unsafe_num : t -> int -> int -> float
val unsafe_text : t -> int -> int -> string
