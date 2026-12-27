@@ stateless

(** Regular buckets of a step function. Times are finite Unix seconds.
    Rows run from the first update through the current bucket, inclusive.
    The last row is live. A NaN event clears the held value until the next
    observation. Min and max include every non-NaN event (even at repeated
    times) and any value held for positive time. The mean weights only
    elapsed time with a value. Empty statistics are NaN.

    {[
      let s = Sampler.create ~width:1. () in
      Sampler.add s ~time:0. 4.;
      Sampler.add s ~time:1.5 8.;
      Sampler.advance s ~time:2.;
      assert (Sampler.mean s 1 = 6.)
    ]} *)

type t : mutable_data

val create : ?origin:float -> ?max_gap:int -> width:float -> unit -> t
(** O(1). Buckets are left-closed, right-open, starting at [origin + k * width]
    for integer [k], with [origin] defaulting to zero. For reciprocal integer
    widths use [k / round (1 / width)] so decimal boundaries like 0.3 for
    100 ms are rounded only once before adding the origin.

    Fill at most [max_gap] intervening buckets per update (default 4096).
    If there are more, omit all intervening rows and carry directly into
    the destination bucket. Row times expose the gap.
    @raise Invalid_argument unless width is finite and positive, origin
    finite and within 2{^50} widths of zero, and [0 <= max_gap < max_int]. *)

val add : t -> time:float -> float -> unit [@@zero_alloc]
(** Advance to [time], then set the held value. Values are finite or NaN.
    Use units in which the bucket integral fits a float. Both updates
    cost O(1) amortised per row touched and allocate only on column growth.
    @raise Invalid_argument for an infinite value or as in {!advance}. *)

val advance : t -> time:float -> unit [@@zero_alloc]
(** Advance the clock, initially holding NaN.
    @raise Invalid_argument for nonfinite or decreasing time, time beyond
    2{^50} widths from zero or the origin, nonfinite bucket edges, or more
    than [max_int] rows (2{^31} - 1 in the browser). *)

val length : t -> int [@@zero_alloc]

(** O(1) readers by row, oldest first. [time] is the left edge.
    @raise Invalid_argument outside [0 .. length t - 1]. *)
val time : t -> int -> float
val last : t -> int -> float
val min : t -> int -> float
val max : t -> int -> float
val mean : t -> int -> float

(** O(1) access to the same columns for kernels. Read only, below {!length}. *)
val unsafe_time : t -> Column.t
val unsafe_last : t -> Column.t
val unsafe_min : t -> Column.t
val unsafe_max : t -> Column.t
val unsafe_mean : t -> Column.t
