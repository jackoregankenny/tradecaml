@@ portable

(** Volume at each price inside a bar. For example:
    {[
      let fp = Footprint.create ~tick:0.25 () in
      Footprint.record fp bars trades;
      Footprint.fill fp bars 0 ~merge:1
    ]} *)
type t : mutable_data

val create : ?tick:float -> unit -> t
(** One row per [tick] of price. Give the market's own tick to see every
    price, at 16 bytes a row between a bar's lowest and highest trade. A bar
    keeps at most 65,536 rows. If its trades spread further, it joins rows
    in twos, then fours and so on.
    Without [tick], the first [record] with bars picks about 1/14 of the
    recent average bar range, never under 1/100,000 of the last close. It
    picks a larger one if a trade ever lands 2{^29} rows from zero.
    Raises Invalid_argument unless [tick] is positive and finite. *)

val record : t -> Bars.t -> Md.Trades.t -> unit [@@zero_alloc]
(** Call after changing either input, before reading. A bar runs from its
    start up to but excluding the next start. The last stays open. Earlier
    trades set direction but have no row until their bars arrive. A buy
    lifts the ask, a sell hits the bid. Only Unknown follows price changes,
    keeping the previous side at the same price (initially buy).
    O(new trades + bars crossed), plus a binary search for historical
    batches. Counts the tape again after older trades, a replacement, or
    bars that change where a counted trade belongs. Storage grows with
    traded price spans and bars between trades. Zero size adds no volume.
    Raises Invalid_argument, changing nothing, for a time that isn't finite
    or a trade [check_trade] refuses. *)

val check_trade : t -> price:float -> size:float -> unit [@@zero_alloc]
(** Check a trade before appending it to the tape. If it passes, [record]
    will always take it. O(1). Raises Invalid_argument for a price that
    isn't finite, or is 2{^29} or more given ticks from zero, or for a
    negative or non-finite size. *)

val tick : t -> float
(** Price per row, 1 until chosen. O(1). *)

val recorded : t -> int
val span : t -> Bars.t -> int -> int
(** Number of bars with volume, and the ticks from bar [i]'s lowest trade
    to its highest, counting both. Zero without any. O(1). *)

val fill : t -> Bars.t -> int -> merge:int -> unit [@@zero_alloc]
(** Fill the output in O(rows kept + rows out). No trades gives zero rows.
    Row [k] starts at [(row0 + k) * tick * merge]. Raises Invalid_argument
    if that needs more than 2{^24} rows. *)

val row0 : t -> int
val rows : t -> int
val bid : t -> int -> float
val ask : t -> int -> float
(** Sells and buys at output row [k]. O(1). *)

val trade_price : t -> int -> int -> float
val trade_size : t -> int -> int -> float
val trade_buy : t -> int -> int -> bool
(** The two biggest trades in bar [i], largest first, earlier first on
    ties. Rank 0 or 1. Missing trades have size zero and price NaN. O(1).
    Invalid bar, rank, row or non-positive merge raises Invalid_argument. *)
