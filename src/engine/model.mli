@@ portable

(** Headless chart state: the data, the view onto it and the plot
    rectangles. Independent of any renderer, so it can drive a browser
    chart, a test or an exporter.

    A line is positioned by time: x is seconds. Bars are positioned by
    index: bar [i] sits at x = [i], so session gaps take no space and times
    only label the axis. Functions taking or returning "x" use whichever
    the data has. *)

type data = Line of Series.t | Bars of Bars.t

(** Price scale modes, as on TradingView. Only [Log] changes the geometry:
    the price view's y range is then in log units (see {!to_y}). [Percent]
    and [Indexed] are linear in price and only relabel it, against the first
    visible value ({!scale_base}): as a change in percent, or with that
    value at 100. *)
type scale = Linear | Log | Percent | Indexed

type t : mutable_data

val create : ?series:Series.t -> unit -> t
(** A line chart model. *)

val create_data : data -> t
val data : t -> data

val set_data : t -> data -> unit
(** Replace the data and fit the view to it. *)

val series : t -> Series.t
(** @raise Invalid_argument when the model holds bars. *)

val bars : t -> Bars.t
(** @raise Invalid_argument when the model holds a line. *)

val set_series : t -> Series.t -> unit
val length : t -> int
val has_data : t -> bool
val data_span : t -> float

val view : t -> View.t

val plot : t -> View.rect
(** The price plot rectangle in renderer pixels; set by the renderer. *)

val volume_plot : t -> View.rect
(** The volume pane under the price plot (bars only); set by the renderer.
    Zero height draws no volume. *)

val lod : t -> Lod.out
(** Line geometry from the last {!update}. *)

val candles : t -> Candles.out
(** Candle geometry from the last {!update}. *)

val autoscale : t -> bool
val set_autoscale : t -> bool -> unit

val update : ?min_bar_px:float -> ?wick:float -> t -> unit
(** Autoscale y (when enabled) and recompute the geometry. For bars,
    [min_bar_px] (default 3) is the narrowest candle before bars are merged
    and [wick] (default 1) the wick width, both in renderer pixels. *)

val autoscale_y : ?data:bool -> ?lo:float -> ?hi:float -> t -> unit
(** Fit y to the visible data, widened to include [lo] and [hi] (e.g.
    indicators drawn on the price scale). With [~data:false], fit only
    [lo]..[hi] (e.g. the closes, for a line style). *)

val visible : t -> int * int
(** Indices [\[i0, i1)] of the points or bars in view (never empty when
    there is data: the nearest point stands in). *)

val fit : t -> unit
(** Show all data with a small right margin, autoscale on. *)

val show_last : t -> int -> unit
(** Bars: show the last [n] bars, autoscale on. Lines: {!fit}. *)

val pan_px : t -> float -> unit
(** Pan by pixels; positive moves the content right (earlier data). *)

val pan_y_px : t -> float -> unit
val zoom_x_at : t -> px:float -> factor:float -> unit
(** Zoom around a pixel x, clamped to sensible spans. [factor] > 1 zooms out. *)

val zoom_y_at : t -> py:float -> factor:float -> unit
(** Zoom y around a pixel y; turns autoscale off. *)

val following : t -> bool
(** Whether the latest point is on screen (live updates keep it there). *)

val append : t -> float -> float -> unit
(** Lines: append a point, scrolling with it when {!following}. *)

val set_last : t -> float -> unit

val append_bar :
  t -> time:float -> open_:float -> high:float -> low:float -> close:float -> volume:float -> unit
(** Bars: append a bar, scrolling with it when {!following}. *)

val tick : t -> price:float -> volume:float -> unit
(** Bars: a trade in the forming bar (see {!Bars.tick}). *)

val prepend_bars : t -> Bars.t -> unit
(** Bars: put older history in front (see {!Bars.prepend}), shifting the
    view so the same bars stay on screen. *)

val follow_from : t -> prev_last_x:float -> unit
(** After the data grew by other means than {!append} or {!append_bar}: if
    the previous last point (at x [prev_last_x]) was on screen, scroll so
    the new last point is. *)

val last_x : t -> float
(** x of the latest point (its time, or its bar index). *)

(** {2 Readouts} *)

val nearest : t -> float -> int
(** Index of the point under data x; [-1] when empty. *)

val x_at : t -> int -> float
val time_at : t -> int -> float
val value_at : t -> int -> float
(** y of a line point, close of a bar. *)

val last_value : t -> float

val interval : t -> float
(** Typical seconds between points. *)

val x_ticks : t -> px_per_x:float -> min_px:float -> Ticks.time_tick array
(** Time-axis ticks for the view, with [t] in x units, labelled in {!time_zone}. *)

val time_zone : t -> Cal.Zone.t
val set_time_zone : t -> Cal.Zone.t -> unit
(** The zone that labels use, UTC to begin with. Only labels change: every time
    you give or get stays in UTC. Daily and longer bars stand for dates, so they
    keep their own. Session profiles still split days at midnight UTC. *)

val time_label : t -> int -> string
(** The full date of point [i] in {!time_zone}, with the time of day unless the
    data is daily or longer. *)

(** {2 Time and x}

    For bars, a time between two bars maps proportionally between them, and
    times outside the data extrapolate at the typical bar interval. For
    lines, x is the time. *)

val x_of_time : t -> float -> float
val time_of_x : t -> float -> float

val snap_time : t -> float -> float
(** The time of the bar slot under x (bars), or x itself (lines). *)

(** {2 Price scale} *)

val scale : t -> scale

val set_scale : t -> scale -> unit
(** Also turns autoscale on: the y range was in the old mode's units. *)

val to_y : t -> float -> float
(** A price in the view's y units: [log] on a log scale ([nan] for prices
    [<= 0]), unchanged otherwise. *)

val of_y : t -> float -> float
(** Inverse of {!to_y}. *)

val scale_base : t -> float
(** The value percent and indexed scales are measured against: the first
    visible point's value or bar's close. *)

val set_margins : t -> top:float -> bottom:float -> unit
(** Autoscale padding as fractions of plot height (default 0.12 / 0.08). *)

val set_right_offset : t -> float -> unit
(** Blank fraction of the width right of the latest point after {!fit}. *)
