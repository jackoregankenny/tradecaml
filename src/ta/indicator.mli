@@ portable

(* Creating or replacing outputs uses the shared index column of Series.indexed. *)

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

type style = Line | Histogram

(** A study of your own, usually built from {!Kernel}s. It gets everything
    the built-ins get: incremental updates, history in front, panes,
    legends and autoscaling.

    {[
      (* ATR 14: Wilder-smoothed true range. *)
      let atr p = Custom {
        name = "ATR " ^ string_of_int p; outputs = [| ("ATR", Line) |];
        hidden = 1; overlay = false; range = None; levels = [||]; warmup = p;
        compute = (fun b ~outs ~hidden ~from ~n ->
          Kernel.true_range ~high:(Bars.unsafe_high b) ~low:(Bars.unsafe_low b)
            ~close:(Bars.unsafe_close b) ~dst:hidden.(0) ~from ~n;
          Kernel.rma ~src:hidden.(0) ~dst:outs.(0) ~first:0 ~p ~from ~n) }
    ]} *)
type custom = {
  name : string;  (** legend label *)
  outputs : (string * style) array;  (** at least one *)
  hidden : int;  (** scratch columns kept between updates *)
  overlay : bool;  (** on the price scale, or in a pane of its own *)
  range : (float * float) option;  (** fixed pane scale; [None] autoscales *)
  levels : float array;  (** reference lines *)
  warmup : int;
      (** Bars before a recursive value forgets where it started (the
          longest period is a safe choice), used when history arrives in
          front. [max_int] requests a full recomputation. *)
  compute : Bars.t -> outs:Column.t array -> hidden:Column.t array -> from:int -> n:int -> unit;
      (** Fill every output and hidden column for bars [\[from, n)]. Columns
          are reserved up to [n]; values before [from] are what this
          function wrote last time. Not checked for allocation. *)
}

type spec =
  | Sma of int  (** simple moving average of the close *)
  | Ema of int  (** exponential moving average of the close *)
  | Bollinger of int * float  (** period, standard deviations *)
  | Rsi of int
  | Macd of int * int * int  (** fast, slow, signal *)
  | Vwap  (** volume-weighted average price, anchored to the UTC day *)
  | Custom of custom

type t : value mod non_float
(** Not [mutable_data]: a {!custom} spec holds a function. *)

val create : spec -> t @@ nonportable
(** @raise Invalid_argument unless periods are in [1, 100000], the Bollinger
    multiplier is positive and custom settings have at least one output,
    nonnegative hidden count and nonnegative warm-up. *)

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

val update : t -> Bars.t -> unit @@ nonportable
(** Bring the outputs up to date with the bars. Cheap when nothing changed;
    starts over when given different bars. On a prepend, close recursive
    state may be reused (relative tolerance [1e-10] on the sum of magnitudes,
    plus [1e-12] absolute). The built-in suffix path is checked for zero
    allocation outside growth. A custom [compute] callback may allocate. *)

val outputs : t -> Series.t array
(** One indexed series per output, valid until the next [update]. *)

val value : t -> int -> int -> float
(** [value t k i]: output [k] at bar [i]. *)
