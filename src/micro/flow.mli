@@ stateless

(** Signed volume by time bucket. Times are Unix seconds, all volumes in
    trade size units. An interval includes its start and excludes the next.

    {[
      let f = Flow.create ~anchor:session_open (Fixed { start = session_open; step = 60. }) in
      Flow.update f tape ~length:30;
      Md.Trades.prepend tape older;
      Flow.update f tape ~length:30;
      Flow.cvd f 29
    ]} *)

type t : mutable_data
type buckets =
  | Fixed of { start : float; step : float }
      (** Start of row i is [start + i * step]. Trades beyond the last
          interval wait until the grid grows. *)
  | Starts of Column.t
      (** Borrowed column, e.g. [Bars.unsafe_time bars]. The caller must
          keep the first [length] entries readable and unchanged except
          when rebuilding. The final bucket is open-ended. *)

val create : ?anchor:float -> buckets -> t
(** O(1). [anchor] limits only CVD to trades at or after this time, even
    mid-bucket. By default it includes every bucketed trade.
    @raise Invalid_argument for non-finite parameters or non-positive step. *)

val update : t -> Md.Trades.t -> length:int -> unit [@@zero_alloc]
(** Follow the same tape. [length] requests 0 to [max_int] buckets,
    including empty ones. O(1) per new trade and bucket crossed or added,
    amortised, allocating only on growth. Prepending trades, shrinking
    the grid or adding a start that splits a previously filled bucket
    triggers a rebuild, O(trades + buckets).
    @raise Invalid_argument for negative length, non-finite or non-increasing
    boundaries, non-finite consumed times, prices or sizes, or negative sizes.
    Volume sums must fit a float. *)

val rebuild : t -> Md.Trades.t -> length:int -> unit [@@zero_alloc]
(** Call after changing tapes or editing previous bucket starts.
    O(trades + buckets), same errors as {!update}. *)

val length : t -> int [@@zero_alloc]
(** O(1). Number of rows. *)

val time : t -> int -> float
val buy : t -> int -> float
val sell : t -> int -> float
val inferred : t -> int -> float
val delta : t -> int -> float
val cvd : t -> int -> float
(** O(1) by zero-based row. Start time, buy and sell volume, volume assigned
    by the tick rule, buy minus sell and cumulative signed volume. Empty
    rows carry CVD forward. Unknown sides follow the last price move on
    the tape (including trades before row zero and zero sizes), defaulting
    to buy before any move. Explicit sides always win.
    @raise Invalid_argument outside [0 .. length t - 1]. *)
