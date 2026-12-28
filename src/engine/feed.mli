@@ portable

(** Data feeds: where a chart gets its bars, by symbol and interval.

    A feed answers asynchronously, through callbacks: the bars before a
    time (history, paged backwards as the user scrolls left), and live
    trades. A {!session} drives one {!Model.t} from a feed: it loads the
    latest page, fetches older pages as the view nears the left edge, drops
    answers that arrive after a switch of symbol or interval, and folds live
    trades into the forming bar. Nothing here owns a timer, so it all runs
    headless. *)

type symbol = { name : string; description : string }

type live = {
  trade_with_side : side:Md.Trades.side -> time:float -> price:float -> volume:float -> unit;
      (** Like [trade], with the side that crossed the spread. *)
  trade : time:float -> price:float -> volume:float -> unit;
      (** A trade: folded into the forming bar, or opening the next. *)
  bar : time:float -> open_:float -> high:float -> low:float -> close:float -> volume:float -> unit;
      (** A whole bar as it stands: replaces the forming bar if it has the
          same time, appends if later, is ignored if older. *)
}
(** What a subscription is told; a feed calls whichever it has. *)

type t = {
  symbols : symbol list;
  history :
    symbol:string -> interval:Interval.t -> before:float -> count:int -> (Bars.t -> unit) -> unit;
      (** The last [count] bars strictly before time [before] ([infinity]
          for the latest), oldest first. Fewer than [count] means there is
          no older history. *)
  subscribe : symbol:string -> interval:Interval.t -> live -> unit -> unit;
      (** Live trades or bar updates from now on; returns the function that
          unsubscribes. *)
}

val slice : Bars.t -> int -> int -> Bars.t
(** A copy of bars [\[i, j)]: handy for answering history requests. *)

val synthetic :
  ?minutes:int ->
  ?trade_every:float ->
  ?trade_step:float ->
  now:float ->
  defer:((unit -> unit) -> unit) ->
  every:(float -> (unit -> unit) -> unit -> unit) ->
  (symbol * float) list ->
  t
(** A deterministic feed for demos and tests. Each symbol (with its
    starting price) gets [minutes] (default 200,000) one-minute bars ending
    at [now], weekends skipped; other intervals are resampled from them.
    Answers go through [defer] (e.g. a timeout, to act like a network).
    Live trades come every [trade_every] seconds of real time through
    [every] (which returns a cancel function), each [trade_step] (default 5)
    seconds of simulated time after the last, and extend the history.
    Cancellation also suppresses callbacks already queued by [every]. *)

val samples : (symbol * float) list
(** Fictional agrichem symbols (urea, DAP, ammonia, potash, glyphosate)
    with starting prices, for {!synthetic}. Not market data. *)

(** {2 Sessions} *)

type event =
  | Loading  (** a symbol or interval was requested *)
  | Loaded  (** its latest bars replaced the model's data *)
  | Prepended of int  (** older bars were added on the left *)
  | Live  (** a live trade changed or added the last bar *)

type session

val session : ?page:int ->
  ?on_trade:(side:Md.Trades.side -> time:float -> price:float -> volume:float -> unit) ->
  t -> Model.t -> session
(** [page] (default 2000) bars per request. [on_trade] sees each accepted trade
    before it changes the bar. [trade] supplies Unknown. Whole bars never call it. *)

val load : session -> symbol:string -> interval:Interval.t -> unit
(** Switch to a symbol and interval: request its latest page, which then
    replaces the model's data, then subscribe to live trades. *)

val backfill : session -> unit
(** Request an older page if the view's left edge is within a screen of
    the first bar and no request is in flight. Cheap: call every frame. *)

val close : session -> unit
(** Unsubscribe and ignore answers still in flight. *)

val symbol : session -> string
val interval : session -> Interval.t
val loading : session -> bool

val exhausted : session -> bool
(** No older history to load. *)

val set_on_event : session -> (event -> unit) -> unit
