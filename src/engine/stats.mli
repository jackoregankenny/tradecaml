@@ portable

(** Fixed-size ring of samples with percentile summaries. Recording never
    allocates; summarising sorts a copy and is meant for reporting. *)

type t : mutable_data

val create : int -> t
(** @raise Invalid_argument unless the sample capacity is positive. *)

val add : t -> float -> unit
val clear : t -> unit
val count : t -> int

type summary = { n : int; mean : float; p50 : float; p95 : float; p99 : float; max : float }

val summary : t -> summary
val count_above : t -> float -> int
