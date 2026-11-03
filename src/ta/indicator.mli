(** Technical indicators over {!Bars}, computed incrementally.

    {[
      let rsi = Indicator.create (Rsi 14) in
      Indicator.update rsi bars;            (* after any change to the bars *)
      Indicator.value rsi 0 i               (* RSI at bar i; nan while warming up *)
    ]}

    Every output is an indexed {!Series.t} (the value for bar [i] at x = [i]),
    so it can be drawn with {!Lod} and autoscaled with {!Series.minmax}.
    [update] recomputes from the first bar edited or appended since the last
    call, so a live tick costs one step per output.

    Definitions follow TradingView's defaults: EMAs are seeded with the SMA
    of their first [p] values, RSI uses Wilder smoothing, Bollinger bands use
    the population standard deviation, and VWAP restarts every UTC day on
    the typical price (high + low + close) / 3. *)

type spec =
  | Sma of int  (** simple moving average of the close *)
  | Ema of int  (** exponential moving average of the close *)
  | Bollinger of int * float  (** period, standard deviations *)
  | Rsi of int
  | Macd of int * int * int  (** fast, slow, signal *)
  | Vwap  (** volume-weighted average price, anchored to the UTC day *)

type style = Line | Histogram

type t : mutable_data

val create : spec -> t
(** @raise Invalid_argument for non-positive periods. *)

val spec : t -> spec

val name : t -> string
(** Short label, e.g. ["RSI 14"]. *)

val output_names : t -> string array
val styles : t -> style array

val overlay : t -> bool
(** Drawn on the price scale (moving averages, bands, VWAP) rather than in a
    pane of its own (RSI, MACD). *)

val fixed_range : t -> (float * float) option
(** A fixed scale for the pane ([0, 100] for RSI); [None] to autoscale. *)

val levels : t -> float array
(** Reference levels to draw (30 and 70 for RSI, 0 for MACD). *)

val update : t -> Bars.t -> unit
(** Bring the outputs up to date with the bars. Cheap when nothing changed;
    starts over when given different bars. *)

val outputs : t -> Series.t array
(** One indexed series per output, valid until the next [update]. *)

val value : t -> int -> int -> float
(** [value t k i]: output [k] at bar [i]. *)
