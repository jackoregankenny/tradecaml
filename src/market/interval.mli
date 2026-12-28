@@ portable

(** Bar intervals ("resolutions"): aligning a time to the start of its
    bar, and resampling fine bars into coarser ones. Times are UTC seconds;
    days start at 00:00 and weeks on Monday. [seconds], [equal], [bar_start]
    and [resample] raise [Invalid_argument] for non-positive durations. *)

type t = Minutes of int | Hours of int | Day | Week

val all : t list
(** 1m 5m 15m 30m 1H 4H D W *)

val seconds : t -> float
val label : t -> string
val of_label : string -> t option
val equal : t -> t -> bool
(** Their bars start at the same moments: [Minutes 60] and [Hours 1] do, [Week] and
    [Hours 168] don't. *)

val bar_start : t -> float -> float
(** Start of the bar holding a finite time.
    @raise Invalid_argument for a non-finite time. *)

val resample : t -> Bars.t -> Bars.t
(** Merge bars that fall in the same bar of the (coarser) interval: first
    open, highest high, lowest low, last close, summed volume, timed at the
    bar's start. *)
