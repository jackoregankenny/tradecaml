@@ portable

(** Comparison, equality and hashing of cell values, allocation-free and
    without polymorphic compare (which the browser bundle forbids).

    Orders are total: [nan] and [""] (missing) sort last in either
    direction, so a descending sort doesn't bring the gaps to the top. *)

val num_cmp : int -> float -> float -> int
(** [num_cmp d x y], [d] 1 ascending or -1 descending. *)

val text_cmp : int -> string -> string -> int
(** By bytes. *)

val num_eq : float -> float -> bool
(** [=], but [nan] equals [nan] (a group key). *)

val text_eq : string -> string -> bool

val num_hash : float -> int
(** Equal under {!num_eq} hash equal ([0.] and [-0.], every [nan]). *)

val text_hash : string -> int

val contains : string -> string -> bool
(** [contains s needle]: [needle], already lower-case, occurs in [s]
    ignoring ASCII case. *)
