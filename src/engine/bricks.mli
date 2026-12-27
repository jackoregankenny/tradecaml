@@ portable

(** Price-only charts: Renko, Line Break, Kagi and Point & Figure. Each turns
    the closes of a bar series into its own bars ("bricks"), formed by price
    moves rather than time, as TradingView's chart types of those names do.

    - Renko: a brick per box of movement; a reversal needs two boxes.
    - Line Break (three lines): a new line when the close passes the last
      line's end; a reversal when it passes the extreme of the last three.
    - Kagi: a vertical line that extends with the price and turns when the
      price comes back by the reversal amount. It's thick (yang) from where it
      rises above the previous shoulder and thin (yin) from where it falls
      below the previous waist.
    - Point & Figure: columns of X (rising) and O (falling) boxes; a new column
      when the price reverses three boxes.

    Bricks are bars: [open] and [close] are the brick's ends, in its
    direction, [high]/[low] its extent, [volume] what traded while it was the
    last brick (Line Break: in bars that closed then), and [time] the source
    bar where it formed (nudged by 1 ms when several form in one bar, as
    times must increase). The box (or reversal) is a nice step of the source
    bars' average true range.

    {!sync} follows the source incrementally. Renko, Kagi and P&F also take
    the forming bar's price on every sync, as from a tick stream, so bricks
    form live and are never taken back; Line Break waits for bars to close.
    Non-finite closes are ignored. Renko and P&F also ignore closes
    whose absolute box number is at least [2^52], beyond the supported
    unit grid. Volume still accrues to the last brick.
    Other changes (a new series, history in front, edits) rebuild: {!bars}
    is then a new value. *)

type kind = Renko | Line_break | Kagi | Point_figure
type t

val create : ?box:float -> kind -> t
(** [box]: a fixed box size (Renko, P&F) or reversal (Kagi), in place of
    the one from the ATR. *)

val kind : t -> kind

val sync : t -> Bars.t -> unit
val bars : t -> Bars.t

val box : t -> float
(** Box size (Renko, P&F) or reversal amount (Kagi); 0 for Line Break. *)

val reversal : int
(** Boxes to reverse a P&F column (3). *)

val thick : t -> int -> bool
(** Kagi: whether segment [i] starts thick. Both accessors raise
    [Invalid_argument] on other styles or indices outside {!bars}. *)

val switch : t -> int -> float
(** Kagi: the price where segment [i] changes thickness, or [nan]. *)
