@@ stateless

(** A columnar trade tape: time, price, size and aggressor side.

    Built on {!Colstore.Column} like [Bars]: appending never copies, and
    history goes in front at the cost of the new trades alone. Times are
    float seconds since the Unix epoch. They never decrease, but may
    repeat: one aggressive order sweeping several levels prints several
    trades at once. A tape holds up to [max_int] trades. Reads and
    append are O(1) amortised, except for the O(log length) search.

    {[
      let tape = Trades.create () in
      Trades.append tape ~time:1.7e9 ~price:5000.25 ~size:3. ~side:Buy;
      Trades.lower_bound tape (Colstore.Float_u.of_float 1.7e9) (* 0 *)
    ]} *)

type t : mutable_data

type side =
  | Buy  (** the buyer crossed the spread *)
  | Sell  (** the seller crossed *)
  | Unknown  (** the feed doesn't say; some studies fall back to the tick rule *)

val create : unit -> t
val length : t -> int

val origin : t -> int
(** Physical position of trade zero. Starts at zero, unchanged by append,
    falls by [k] when [k] trades are prepended. O(1). *)

val version : t -> int
(** Counts every mutation. *)

val append : t -> time:float -> price:float -> size:float -> side:side -> unit [@@zero_alloc]
(** @raise Invalid_argument if [time] is NaN or before the last trade's,
    or the tape is full. *)

val prepend : t -> t -> unit
(** [prepend t older] puts [older]'s trades in front of [t]'s in O(length older).
    @raise Invalid_argument if the combined length exceeds [max_int],
    [older] is [t], or unless [older] ends at or
    before [t] starts. *)

val time : t -> int -> float
val price : t -> int -> float
val size : t -> int -> float
val side : t -> int -> side [@@zero_alloc]
(** By index, [0] the oldest. @raise Invalid_argument out of range. The
    float readers box their result unless inlined, so they don't promise
    [[@zero_alloc]]. *)

val lower_bound : t -> float# -> int [@@zero_alloc]
(** The first index at or after a time, or [length]: a binary search. The
    time is unboxed so a call that isn't inlined boxes nothing.
    @raise Invalid_argument for a NaN query. *)
