@@ portable

(** Footprint (order flow): the volume traded at each price inside each bar,
    split into bid volume (sells hitting the bid) and ask volume (buys
    lifting the ask).

    Bars carry no trades, so a bar's footprint is synthesised from its OHLC
    until it trades live: price walks open, low, high, close for a rising
    bar (open, high, low, close for a falling one) through every price row,
    trading a noisy amount at each; moving up lifts the ask, moving down hits
    the bid. Rows the walk crosses more than once get more, so volume bunches
    inside the range. It's deterministic per bar.

    Live trades are recorded for real by {!sync}: the growth of the last
    bar's volume goes to its close, classified by the tick rule (an uptick
    lifts the ask, a downtick hits the bid, an unchanged price keeps the last
    side). Recorded bars are kept by physical position, so history loaded in
    front leaves them alone. *)

type t : mutable_data

val create : unit -> t

val sync : t -> Bars.t -> unit
(** Record what traded in the last bar since the last call; call once per
    frame. Other bars (a new symbol or interval) start over and pick a new
    {!tick}. The initial side is ask until a price move establishes it.
    The tick is a nice step about a fourteenth of the recent bars' range. *)

val tick : t -> float
(** Price per row: row [r] holds prices in [\[r * tick, (r + 1) * tick)]. *)

val fill : t -> Bars.t -> int -> merge:int -> unit
(** The footprint of bar [i], in rows of [merge] ticks: output row [k] is
    price row [row0 + k] of size [merge * tick]. Allocation-free after
    buffer growth. [merge] must be positive, the bar index in bounds
    and absolute price row numbers below [max_int / 4]. Invalid inputs
    raise [Invalid_argument], including non-finite prices in synthesis. *)

val row0 : t -> int
val rows : t -> int
val bid : t -> int -> float
val ask : t -> int -> float
(** Volume of output row [k] after {!fill}.
    @raise Invalid_argument unless [0 <= k < rows]. *)

val recorded : t -> int
(** Bars recorded from live trades. *)
