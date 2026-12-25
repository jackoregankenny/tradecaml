(** Activity bars. Time is the first print's Unix timestamp, which can
    repeat across bars. Use the row index as the key.

    {[
      let bars = Trade_bars.create (Volume 500.) in
      Trade_bars.update bars tape;
      Trade_bars.length bars
    ]} *)

type t : mutable_data
type threshold =
  | Trades of int  (** Number of prints, including zero sizes, 1 to [max_int]. *)
  | Volume of float  (** Sum of sizes. *)
  | Notional of float  (** Sum of price times size. *)

val create : threshold -> t
(** O(1). @raise Invalid_argument unless the threshold is finite and positive. *)

val update : t -> Md.Trades.t -> unit [@@zero_alloc]
(** Append from the same tape. The trade reaching or crossing the threshold
    closes its bar in full. This preserves prints and bounds work even for
    a huge trade. No excess carries forward. Amortised O(1) per new trade,
    allocating only on growth. Zero sizes still contribute to OHLC.
    Sizes must be non-negative, times, prices and price times size finite, and
    prices non-negative for {!Notional} bars (a spread can trade below zero),
    or [Invalid_argument] is raised. Per-bar sums must fit a float. *)

val rebuild : t -> Md.Trades.t -> unit [@@zero_alloc]
(** Call after prepending history or changing tape. O(trades), same errors
    as {!update}. *)

val length : t -> int [@@zero_alloc]
(** O(1). Includes the live bar, up to [max_int] rows. *)

val time : t -> int -> float
val open_ : t -> int -> float
val high : t -> int -> float
val low : t -> int -> float
val close : t -> int -> float
val volume : t -> int -> float
val notional : t -> int -> float
val count : t -> int -> int [@@zero_alloc]
val closed : t -> int -> bool [@@zero_alloc]
(** O(1) by zero-based row. Prices in trade price units, totals in the
    units of the corresponding threshold. Only the last row can be open.
    @raise Invalid_argument outside [0 .. length t - 1]. *)
