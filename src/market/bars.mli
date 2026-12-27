@@ portable

(** Columnar OHLCV bars with O(log n) range extrema.

    Times are finite seconds since the Unix epoch and must strictly increase. They
    label the bars but don't position them: a candle chart places bar [i] at
    x = [i], so session gaps (nights, weekends, holidays) take no space. *)

type t : mutable_data

val create : unit -> t

val of_arrays :
  time:Float.Array.t ->
  open_:Float.Array.t ->
  high:Float.Array.t ->
  low:Float.Array.t ->
  close:Float.Array.t ->
  volume:Float.Array.t ->
  t

val length : t -> int

val version : t -> int
(** Incremented on every mutation. *)

val min_edit_since : t -> int -> int
(** Lowest index appended or edited after version [v], as an index now:
    [max_int] when no existing bar changed, [0] when more than 64 mutations
    happened or the version is outside the retained history. {!prepend} edits no existing bar and isn't reported: compare
    {!origin}. *)

val origin : t -> int
(** Physical position of bar 0 (see {!Column}): falls by [k] when {!prepend}
    adds [k] bars. Merged groups are pinned to multiples of their size in
    this numbering, so they don't change when history is added. *)

val time : t -> int -> float
val open_ : t -> int -> float
val high : t -> int -> float
val low : t -> int -> float
val close : t -> int -> float
val volume : t -> int -> float
val first_time : t -> float
val last_time : t -> float
val last_close : t -> float

val append :
  t -> time:float -> open_:float -> high:float -> low:float -> close:float -> volume:float -> unit
(** @raise Invalid_argument if [time] isn't finite or isn't after the last bar's. *)

val set :
  t -> int -> open_:float -> high:float -> low:float -> close:float -> volume:float -> unit

val prepend : t -> t -> unit
(** [prepend t older] puts [older]'s bars in front of [t]'s (history
    loaded on the left). O(k + log n): nothing existing moves, and caches
    keyed on [t] extend themselves by the new bars.
    @raise Invalid_argument unless [older] ends before [t] starts. *)

val tick : t -> price:float -> volume:float -> unit
(** A trade in the last (forming) bar: close becomes [price], high/low
    extend to it, volume accumulates. *)

val price_range : t -> int -> int -> Pyramid.range -> unit
(** Lowest low and highest high over indices [\[i, j)], clipped to the bars.
    Empty ranges give [infinity, neg_infinity], as for [volume_range]. *)

val volume_range : t -> int -> int -> Pyramid.range -> unit

val index_at_or_after : t -> float -> int
(** First index whose time is [>=] the given time, or [length]. *)

val footprint : t -> int
(** Bytes held. *)

(** {2 Unsafe access for hot loops}

    The backing columns. Only indices below [length t] are meaningful. *)

val unsafe_time : t -> Column.t
val unsafe_open : t -> Column.t
val unsafe_high : t -> Column.t
val unsafe_low : t -> Column.t
val unsafe_close : t -> Column.t
val unsafe_volume : t -> Column.t
