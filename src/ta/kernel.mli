@@ stateless

(** The cores most indicators are built from: rolling windows, smoothing,
    extremes, change, true range and running sums, over float columns.

    {[
      (* Stochastic %K 14: where the close sits in the last 14 bars' range. *)
      Kernel.highest ~src:high ~dst:hh ~first:0 ~p:14 ~from ~n;
      Kernel.lowest ~src:low ~dst:ll ~first:0 ~p:14 ~from ~n;
      for i = from to n - 1 do
        Column.set k i (100. *. (Column.get close i -. Column.get ll i)
                        /. (Column.get hh i -. Column.get ll i))
      done
    ]}

    Every kernel fills [dst] for bars [\[from, n)] from [src], whose values
    are valid from index [first] on. Before a value is defined, [dst] is
    [nan]. Kernels are incremental: called with a later [from], they read
    only what they wrote before [from] (and [src]), so a live tick costs
    O(1) per kernel after an O(p) warm start. All are [[@zero_alloc]].

    Columns must be reserved up to [n] ({!Column.reserve}). [src] and
    [dst] must be different columns. A warm-up beyond the input fills
    the requested range with [nan], even if the seed would exceed [max_int].
    For SMA, WMA, standard deviation and extrema, a window containing
    a NaN gives NaN. Output resumes at the next complete window.
    Period-one averages copy each input, including after a NaN.
    @raise Invalid_argument unless [0 <= from <= n], [first >= 0],
    [lag >= 0] and [p >= 1] where applicable. *)

val sma : src:Column.t -> dst:Column.t -> first:int -> p:int -> from:int -> n:int -> unit
(** Simple moving average of the last [p] values. Defined from
    [first + p - 1]. *)

val ema : src:Column.t -> dst:Column.t -> first:int -> p:int -> from:int -> n:int -> unit
(** Exponential moving average, [alpha = 2 / (p + 1)], seeded with the SMA
    of the first [p] values (TradingView's [ta.ema]). Defined from
    [first + p - 1]. *)

val rma : src:Column.t -> dst:Column.t -> first:int -> p:int -> from:int -> n:int -> unit
(** Wilder's smoothing, [alpha = 1 / p], seeded with an SMA (TradingView's
    [ta.rma], used by RSI and ATR). Defined from [first + p - 1]. *)

val wma : src:Column.t -> dst:Column.t -> first:int -> p:int -> from:int -> n:int -> unit
(** Linearly weighted moving average: weight [p] on the latest value down
    to 1 on the oldest. Defined from [first + p - 1]. *)

val stdev : src:Column.t -> dst:Column.t -> first:int -> p:int -> from:int -> n:int -> unit
(** Population standard deviation of the last [p] values, as Bollinger
    bands use. Defined from [first + p - 1]. *)

val highest : src:Column.t -> dst:Column.t -> first:int -> p:int -> from:int -> n:int -> unit
(** Maximum of the last [p] values. Defined from [first + p - 1].
    Amortised O(1) per bar; O(p) per bar only on a strictly falling input. *)

val lowest : src:Column.t -> dst:Column.t -> first:int -> p:int -> from:int -> n:int -> unit
(** Minimum of the last [p] values, as {!highest}. *)

val change : src:Column.t -> dst:Column.t -> first:int -> lag:int -> from:int -> n:int -> unit
(** [src.(i) - src.(i - lag)]. Defined from [first + lag]. *)

val true_range :
  high:Column.t -> low:Column.t -> close:Column.t -> dst:Column.t -> from:int -> n:int -> unit
(** The bar's range extended to the previous close; [high - low] on bar 0. *)

val cumsum : src:Column.t -> dst:Column.t -> first:int -> from:int -> n:int -> unit
(** Running sum from [first]; [nan] inputs count as 0. Defined from
    [first]. *)
