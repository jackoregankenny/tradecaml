@@ stateless

(** Exponentially weighted moments of one stream or a pair. All operations
    take O(1) time and space. Use observation numbers [0, 1, ...] as the
    clock for decay per observation, or timestamps in seconds for elapsed
    time. Use the same unit for the half-life.

    {[
      let t = Stats.Ewm.create ~half_life:10. in
      Stats.Ewm.add t ~at:#0. #3.;
      Stats.Ewm.add t ~at:#10. #6.;
      Stats.Ewm.mean t (* #5. *)
    ]} *)

type t : mutable_data

val create : half_life:float -> t
(** @raise Invalid_argument unless [half_life] is finite and positive. *)

val add_pair : t -> at:float# -> float# -> float# -> unit [@@zero_alloc]
(** Add x and y with unit weight. At time T the weight of an observation
    at s is [2^((s - T) / half_life)]. Ties thus have equal weight.
    A non-finite x or y skips the whole pair, including the clock update.
    Use scales where differences and second moments fit in a float.
    @raise Invalid_argument for a non-finite time or one before the last
    accepted time, checked even for skipped pairs. *)

val add : t -> at:float# -> float# -> unit [@@zero_alloc]
(** [add t ~at x] is [add_pair t ~at x x]. *)

(** All readers return NaN before the first sample. *)

val mean : t -> float# [@@zero_alloc]
val mean_y : t -> float# [@@zero_alloc]
(** Weighted means of x and y respectively, in input units. *)

val variance : t -> float# [@@zero_alloc]
val variance_y : t -> float# [@@zero_alloc]
val covariance : t -> float# [@@zero_alloc]
(** Population moments without bias correction. Covariance is
    [sum(w * (x - mean) * (y - mean_y)) / sum(w)] in product units.
    Variances use the same formula with each stream paired with itself. *)

val correlation : t -> float# [@@zero_alloc]
(** Covariance divided by both standard deviations, clamped to
    [-1, 1]. NaN for zero variance or non-finite moments. *)
