@@ portable

(** Which rows pass: at most one predicate per column, all of which must
    hold, and a quick search, every word of which must occur in some text
    column. Evaluation reads the source directly and allocates nothing. *)

type t

val create : Schema.column array -> t

val set : t -> int -> Schema.pred option -> unit
(** @raise Invalid_argument for a text predicate on a numeric column or
    the reverse. *)

val get : t -> int -> Schema.pred option

val set_search : t -> string -> unit
(** Space-separated words, matched ignoring ASCII case; [""] for none. *)

val search : t -> string

val passes : t -> Source.t -> int -> bool
(** [nan] fails every numeric test. *)

val iter_inputs : t -> (int -> unit) -> unit
(** The columns {!passes} reads. *)
