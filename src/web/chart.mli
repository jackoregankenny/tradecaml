(** Interactive, GPU-accelerated chart for the browser: a line, or
    candles over a volume pane.

    {[
      let chart = Chart.create ~parent ~theme:Theme.dark (Series.of_arrays xs ys) in
      Chart.append chart x y   (* live data; the view follows the latest point *)

      let chart = Chart.create_candles ~parent (Bars.of_arrays ~time ~open_ ...) in
      Chart.tick chart ~price ~volume   (* a trade in the forming bar *)
    ]}

    Candles sit on a bar-index axis like TradingView's: nights, weekends and
    holidays take no space.

    Rendering is on demand: nothing runs while the chart is idle. Mutations
    schedule one frame on the next animation tick. *)

open Tradecaml

type t

type renderer_kind = Webgpu | Canvas2d

val renderer_name : renderer_kind -> string

val create :
  ?theme:Theme.t ->
  ?renderer:renderer_kind ->
  ?name:string ->
  ?on_ready:(renderer_kind -> unit) ->
  parent:Jsx.t ->
  Series.t ->
  t
(** Mount a chart filling [parent] (a DOM element). WebGPU initialises
    asynchronously and falls back to Canvas 2D when unavailable; [on_ready]
    reports the renderer in use. *)

val create_candles :
  ?theme:Theme.t ->
  ?renderer:renderer_kind ->
  ?name:string ->
  ?on_ready:(renderer_kind -> unit) ->
  ?visible_bars:int ->
  parent:Jsx.t ->
  Bars.t ->
  t
(** Mount a candle chart with a volume pane. It opens on the last
    [visible_bars] bars (default 150); {!reset} returns there. *)

val destroy : t -> unit

(** {2 Data} *)

val set_series : t -> Series.t -> unit
val append : t -> float -> float -> unit
val set_last : t -> float -> unit

val set_bars : t -> Bars.t -> unit
val append_bar :
  t -> time:float -> open_:float -> high:float -> low:float -> close:float -> volume:float -> unit

val tick : ?side:Trades.side -> t -> price:float -> volume:float -> unit
(** One trade in the forming bar. Defaults to Unknown. Uses the bar start
    or the last trade time, whichever is later. Raises Invalid_argument,
    changing nothing, without a bar or for a trade
    {!Tradecaml.Footprint.check_trade} refuses. *)

val set_trades : ?tick:float -> t -> Trades.t -> unit
(** Replace the chart's tape without changing bar totals. [tick] sets the
    footprint's price per row, see {!Tradecaml.Footprint.create}. Left out,
    the rows stay as they are. Raises Invalid_argument, changing nothing, for
    a tape {!Tradecaml.Footprint.record} refuses.

    The chart appends live trades to this same tape, about 33 bytes each. A
    late trade takes the last one's time. After you change the tape yourself,
    by loading older trades for example, call this again. Two charts fed the
    same live trades each need their own tape, or every trade counts twice. *)

val book : t -> Book.t option
val set_book : t -> Book.t -> unit
(** Attach depth. Raises Invalid_argument unless the book was created on the
    very bars the chart shows. Charts of the same bars can share one book.
    Call [invalidate] after [Book.record]. Replacing the bars, as a change of
    symbol or interval does, clears both tape and book. *)

(** {2 Data feeds}

    Candle charts can take their bars from a {!Feed.t}, by symbol and
    interval, like TradingView's datafeeds: the latest page loads first,
    older pages load as you scroll towards the left edge, and live trades
    update the forming bar. Indicators and drawings carry over: drawings
    are anchored in time, and indicators recompute when history is added. *)

val connect : t -> Feed.t -> symbol:string -> interval:Interval.t -> unit
(** @raise Invalid_argument on a line chart. *)

val disconnect : t -> unit
(** Stop following the feed (also done by {!set_bars}). *)

val set_symbol : ?interval:Interval.t -> t -> string -> unit
(** Give [interval] to change both with one request. *)

val set_interval : t -> Interval.t -> unit
(** @raise Invalid_argument when no feed is connected. *)

val session : t -> Feed.session option

val set_on_feed_event : t -> (Feed.event -> unit) -> unit
(** Loading, loaded, history prepended, live update: e.g. for a spinner. *)

(** {2 Indicators}

    Candle charts only. Moving averages, Bollinger bands and VWAP are drawn
    over the price; RSI and MACD get a pane of their own under the volume.
    Panes share the time axis and crosshair, autoscale (RSI is fixed at
    0–100), and are resized by dragging the line between them. Indicators
    follow live data: a tick recomputes one value per output. *)

val add_indicator : t -> Indicator.spec -> Indicator.t
(** @raise Invalid_argument on a line chart or for bad parameters. *)

val remove_indicator : t -> Indicator.t -> unit
val indicators : t -> Indicator.t list

(** {2 Tracks}

    Your own timestamped points (fills, inventory, P&L), placed inside the
    bars that hold their times. See {!Track}. *)

val add_track : t -> Track.t -> unit
(** Adds it over the price or in a pane of its own ({!Track.overlay}).
    After {!Track.add}, call {!invalidate} (any data change also redraws).
    Hidden while a brick style is shown. @raise Invalid_argument on a line
    chart. *)

val remove_track : t -> Track.t -> unit
val tracks : t -> Track.t list

(** {2 Drawings}

    Trend lines, rays, horizontal and vertical lines, rectangles and
    Fibonacci retracements on the price pane (see {!Drawing}). Arm a tool
    with {!set_tool}, then click once (horizontal/vertical lines) or twice
    in the price pane; the tool disarms itself after one drawing. Click a
    drawing to select it, drag a handle to move one anchor or the body to
    move it all; Delete removes the selection, Escape cancels. With the
    magnet on, prices snap to the nearest open/high/low/close. *)

val set_tool : t -> Drawing.kind option -> unit
val tool : t -> Drawing.kind option
val set_magnet : t -> bool -> unit
val magnet : t -> bool
val drawings : t -> Drawing.t list
val set_drawings : t -> Drawing.t list -> unit

val set_on_tool : t -> (Drawing.kind option -> unit) -> unit
(** Called when the armed tool changes by itself (a drawing was finished
    or cancelled), to update a toolbar. *)

val set_on_drawings_change : t -> (unit -> unit) -> unit
(** Called after a drawing is added, moved or removed, e.g. to save them
    with {!Drawing.to_string}. *)

(** {2 Bar style}

    Candles, hollow candles, OHLC bars, Heikin-Ashi, line, area or baseline,
    as on TradingView. Line styles draw the closes and scale to them; the
    baseline splits at the middle of the price pane. Volume, indicators and
    drawings work in every style. *)

val chart_style : t -> Style.t

val set_chart_style : t -> Style.t -> unit
(** @raise Invalid_argument on a line chart. *)

(** {2 Volume profile}

    The visible-range volume profile: volume at each price over the bars in
    view, growing left from the price axis. Rising and falling bars' volume
    sit side by side; the 70% value area around the busiest price is drawn
    stronger, and a line marks the busiest price (the point of control). It
    follows panning and live data incrementally (see {!Profile}). *)

val volume_profile : t -> bool

val set_volume_profile : t -> bool -> unit
(** @raise Invalid_argument on a line chart. *)

(** {2 Price scale}

    Regular, logarithmic, percent (change since the first visible bar) or
    indexed to 100, as on TradingView. Also toggled by the [%], [log] and
    [A] (autoscale) buttons in the corner under the price axis. Switching
    turns autoscale on. *)

val scale : t -> Model.scale
val set_scale : t -> Model.scale -> unit

val data_changed : t -> prev_last_x:float -> unit
(** The data was mutated directly (not through this module): redraw, and
    keep following the latest point if it was on screen ([prev_last_x] is
    {!Model.last_x} from before the change). Only the touched LOD columns
    or candle groups are recomputed. *)

val model : t -> Model.t
(** The model being drawn: the data, or its bricks in a price-only style
    ({!Style.bricks}). Pan and zoom through this one. *)

val source : t -> Model.t
(** The data the API and the feed change, whatever is drawn. *)

(** {2 View and appearance} *)

val fit : t -> unit
(** Show all the data. *)

val reset : t -> unit
(** The default view: the last [visible_bars] bars, or all of a line. Also
    bound to double-click and Home. *)

val theme : t -> Theme.t
val set_theme : t -> Theme.t -> unit
val set_name : t -> string -> unit

val set_time_zone : t -> Zone.t -> unit
(** Label times in this zone, such as [Zone.new_york], instead of UTC. The times
    you pass in stay in UTC. See {!Model.set_time_zone}. *)

val kind : t -> renderer_kind
val set_renderer : ?on_ready:(renderer_kind -> unit) -> t -> renderer_kind -> unit

val invalidate : t -> unit
(** Mark the geometry dirty (after changing {!model} directly) and schedule a frame. *)

val request : t -> unit
(** Schedule a frame without invalidating anything. *)

(** {2 Instrumentation} *)

type stats = {
  work : Frame_stats.t;  (** main-thread ms per frame *)
  geom : Frame_stats.t;  (** autoscale, ticks, label layout, LOD *)
  series : Frame_stats.t;  (** issuing the series draw (CPU side only) *)
  axes : Frame_stats.t;
  overlay : Frame_stats.t;
  interval : Frame_stats.t;  (** ms between consecutive animated frames *)
}

val set_on_hover : t -> (int -> unit) -> unit
(** Called with the index of the point under the crosshair whenever it
    changes, or [-1] when the pointer leaves the plot. *)

(** {2 Linking charts}

    What a multi-chart layout needs to keep charts in step: the visible
    range as times, a callback when it changes, and another chart's
    crosshair drawn at a time. Times work across intervals and styles. *)

val time_range : t -> float * float
(** The visible range as times (seconds), extrapolated past the data. *)

val set_time_range : t -> from:float -> until:float -> unit
(** Show [from, until]; this change doesn't call {!set_on_view}'s callback,
    so linked charts don't echo it back. *)

val set_on_view : t -> (unit -> unit) -> unit
(** Called after a frame in which the visible range changed: pan, zoom,
    following live data, a new page of history. *)

val hover_time : t -> float
(** The time of the candle under the crosshair (the first bar of a merged
    group), [nan] when the pointer is elsewhere. Current in {!set_on_hover}'s
    callback. *)

val set_sync_time : t -> float -> unit
(** Draw a vertical crosshair, with its time tag, through the bar holding
    this time while the pointer is elsewhere, and show that bar in the
    legend; [nan] removes it. *)

val stats : t -> stats
val reset_stats : t -> unit

val render_now : t -> unit
(** Run a frame synchronously, without waiting for requestAnimationFrame. *)

val add_driver : t -> (t -> float -> bool) -> unit
(** Call [f chart timestamp] before each frame until it returns [false]. *)

val set_pointer : t -> x:float -> y:float -> hover:bool -> unit
(** Synthetic pointer position in CSS px, for scripted benchmarks. *)

val plot_size_css : t -> float * float
