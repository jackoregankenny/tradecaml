@@ portable

(** Axis ticks: "nice" numeric steps and calendar-aware time steps.
    Times are seconds since the Unix epoch, in UTC. Calendar labels and tick
    generation raise [Invalid_argument] for nonfinite dates or endpoints
    more than a billion days from the epoch. Very wide windows use coarser
    calendar units to bound the number of candidates. *)

val nice_step : float -> float
(** Round a positive step up, saturating at [Float.max_float]. Nonpositive
    values and NaN give 1. *)

val decimals_for : float -> int
(** Decimal places for a positive step, zero for nonpositive or nonfinite inputs. *)

type numeric = { step : float; decimals : int; values : float array }

val numeric : lo:float -> hi:float -> count:int -> numeric
(** Roughly [count] ticks on multiples of 1, 2 or 5 × 10^k inside [\[lo, hi\]].
    Returns at most 1000 distinct ticks, none for reversed or nonfinite bounds. *)

val log : lo:float -> hi:float -> count:int -> numeric
(** Roughly [count] ticks for a log scale over prices [\[lo, hi\]] ([lo > 0]):
    evenly spaced in log space, each rounded to a nice value at its local
    step. [step] is [nan]; [decimals] covers the finest tick.
    At most 1000 ticks, none for invalid or nonfinite bounds. *)

val format_number : decimals:int -> float -> string
(** Fixed decimals with thousands separators, e.g. ["12,345.68"]. *)

(** {2 Calendar} *)

val days_of_civil : int -> int -> int -> int
val civil_of_days : int -> int * int * int
val days_in_month : int -> int -> int

(** {2 Time ticks} *)

type unit_ = Seconds of float | Days of int | Months of int | Years of int

type time_tick = {
  t : float;
  label : string;
  weight : int;  (** 0 time of day, 1 day, 2 month, 3 year *)
}

val label_for : unit_:unit_ -> float -> time_tick

val time : x0:float -> x1:float -> px_per_sec:float -> min_px:float -> time_tick array
(** Ticks at least [min_px] apart, labelled TradingView-style. *)

val bars :
  i0:int ->
  i1:int ->
  time:(int -> float) ->
  index_at:(float -> int) ->
  px_per_bar:float ->
  min_px:float ->
  time_tick array
(** Ticks for a bar-index axis showing bars [i0..i1]: calendar boundaries
    snapped to the first bar at or after them ([index_at]), at least
    [min_px] apart, the stronger boundary winning a collision. In the result
    [t] is the bar index (as a float) and the label is the bar's own date or
    time, so a tick that lands after a weekend reads Monday's date.
    Negative [i0] raises [Invalid_argument]. *)

val format_time : with_time:bool -> float -> string
(** e.g. ["Tue 14 Mar '23  09:31"]. *)
