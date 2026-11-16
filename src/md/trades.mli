(** A columnar trade tape: time, price, size and aggressor side.

    Built on {!Colstore.Column} like [Bars], so appending never copies and
    history goes in front at the cost of the new trades alone. Times are
    float seconds since the Unix epoch and never decrease; several trades
    may share a time (one aggressive order sweeping levels). Prices and
    sizes are floats, as a feed delivers them: convert with
    {!Instrument.to_ticks} where integer ticks are needed. *)

type t : mutable_data

type side =
  | Buy  (** the buyer crossed the spread: a lift of the offer *)
  | Sell  (** the seller crossed: a hit of the bid *)
  | Unknown  (** the feed doesn't say; studies fall back to the tick rule *)

val create : unit -> t
val length : t -> int

val version : t -> int
(** Incremented on every mutation. *)

val origin : t -> int
(** Physical position of trade 0 (see {!Colstore.Column}): falls by [k] when
    {!prepend} adds [k] trades, so a cache pinned to physical positions
    stays valid. *)

val append : t -> time:float -> price:float -> size:float -> side:side -> unit
(** O(1) and [[@zero_alloc]].
    @raise Invalid_argument if [time] is before the last trade's. *)

val prepend : t -> t -> unit
(** [prepend t older] puts [older]'s trades in front of [t]'s. O(k).
    @raise Invalid_argument unless [older] ends at or before [t]'s first
    trade. *)

val time : t -> int -> float
val price : t -> int -> float
val size : t -> int -> float
val side : t -> int -> side
(** By index, [0] the oldest. @raise Invalid_argument out of range. *)

val lower_bound : t -> float# -> int
(** First index whose time is [>=] the given time, or [length]. O(log n),
    [[@zero_alloc]]; the time is unboxed so a non-inlined call boxes
    nothing. *)

val footprint : t -> int
(** Bytes held. *)

(** {2 Unsafe access for hot loops}

    The backing columns, by logical index; only indices below [length t]
    are meaningful. The side column holds [1.] (buy), [-1.] (sell) and [0.]
    (unknown), so a signed volume is [size *. side]. *)

val unsafe_time : t -> Column.t
val unsafe_price : t -> Column.t
val unsafe_size : t -> Column.t
val unsafe_side : t -> Column.t
