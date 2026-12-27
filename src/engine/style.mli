@@ portable

(* The close series uses the shared index column of Series.indexed. *)

(** Bar chart styles, as on TradingView, and the derived series some of
    them draw.

    Candles, hollow candles and OHLC bars draw the bars themselves through a
    {!Candles.layout}. [Svp] (session volume profile) draws candles with a
    profile per session behind them and [Tpo] a time-price profile per
    session instead (see {!Sessions}). Heikin-Ashi draws candles of derived bars; line, area
    and baseline draw the closes. The derived series follow the source
    incrementally: a live tick recomputes one bar. *)

type t =
  | Candles | Hollow | Volume_candles | Heikin_ashi | Bars | High_low | Columns | Line | Markers | Step
  | Area | Hlc_area | Baseline | Svp | Tpo | Footprint | Heatmap | Renko | Line_break | Kagi
  | Point_figure

val all : t list
val name : t -> string
(** ["candles"], ["hollow"], ["volume-candles"], ["heikin-ashi"], ["bars"], ["high-low"],
    ["columns"], ["line"], ["line-markers"], ["step-line"], ["area"], ["hlc-area"], ["baseline"],
    ["svp"], ["tpo"], ["footprint"] (bid and ask volume per price, see {!Footprint}),
    ["heatmap"] (order-book depth over time, see {!Book}), ["renko"], ["line-break"], ["kagi"],
    ["point-figure"] (price-only charts, see {!Bricks}) *)

val label : t -> string
val of_name : string -> t option

val layout : t -> Candles.layout
(** How {!Candles} draws each bar in this style ([Hidden] for line styles,
    which keep only the volume bars). *)

(** {2 Derived series} *)

type derived

val derived : unit -> derived @@ nonportable

val closes : derived -> Bars.t -> Series.t @@ nonportable
(** The closes as an indexed series (for line, area and baseline), brought
    up to date with the bars. *)

val heikin_ashi : derived -> Bars.t -> Bars.t
(** Heikin-Ashi bars, brought up to date: close = (O + H + L + C) / 4,
    open = midpoint of the previous HA open and close (the first bar's
    (O + C) / 2), high and low widened to include them. Same times and
    volumes as the source. *)

val bricks : t -> Bricks.kind option
(** The price-only chart a style draws, whose bricks replace the bars on the
    chart's x axis. *)
