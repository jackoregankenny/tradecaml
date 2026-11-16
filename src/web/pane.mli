(** A horizontal band of a plot with its own y scale, ticks and labels.

    Panes stack top to bottom by weight and share the x axis: a chart
    copies its view's x range into each pane's {!t.yv} every frame (see
    {!follow}) and scales y per pane. Separators between panes can be
    dragged to move weight from one to its neighbour ({!resize}). All
    geometry is in device px. *)

open Tradecaml

type t = private {
  rect : View.rect;  (** where the pane is, device px *)
  yv : View.t;  (** its view: x from the plot's, y its own *)
  mutable weight : float;  (** share of the stack's height *)
  mutable ticks : Ticks.numeric;  (** in label units: price, percent, index... *)
  mutable base : float;  (** what label units are relative to, or nan *)
  mutable values : float array;  (** where each tick sits, in [yv]'s y *)
  mutable labels : string array;  (** one per tick, reformatted only when the ticks change *)
}

val create : ?rect:View.rect -> ?yv:View.t -> float -> t
(** [create weight], on a fresh rect and view unless given (the chart's
    price pane shares its model's). *)

(** {2 Scale} *)

val follow : t -> View.t -> unit
(** Take [v]'s x range. *)

val set_y : t -> lo:float -> hi:float -> dpr:float -> unit
(** Show [lo, hi] exactly (e.g. RSI's 0–100), with a tick about every 30
    CSS px. *)

val fit : t -> lo:float -> hi:float -> dpr:float -> unit
(** Show [lo, hi] with 10% headroom each side ([-1, 1] when empty, a
    small span around a constant), ticked as {!set_y}. *)

val set_ticks :
  ?base:float -> ?at:(float -> float) -> ?label:(int -> float -> string) -> t -> Ticks.numeric -> unit
(** Ticks made elsewhere, as for a price axis in percent or log: [at]
    maps a tick to [yv]'s y (default the identity) and [label decimals v]
    formats it (default plain numbers). Labels are remade only when the
    ticks or [base] differ from the last ones. *)

val label_decimals : t -> int
(** Decimals for a value read off this pane (the crosshair's tag, a
    legend): one more than its ticks, at least 2. *)

(** {2 Stacking} *)

val stack : t array -> total:float -> unit
(** Lay panes out top to bottom from y = 0 over [total] device px, by
    weight, 1 px apart; the last takes what rounding leaves. *)

val bottom : t array -> float
(** The lowest pane's bottom edge. *)

val separator_at : t array -> y:float -> tol:float -> int
(** The separator within [tol] of [y]: [k] for the line under pane [k],
    or [-1]. *)

val resize : t array -> above:int -> float -> min_h:float -> unit
(** [resize ps ~above dy ~min_h] moves the separator under pane [above]
    by [dy] device px, keeping both neighbours at least [min_h] tall. *)

(** {2 Drawing} *)

val draw_grid : Canvas.t -> Paint.t -> dpr:float -> right:float -> t -> unit
(** [draw_grid c paint ~dpr ~right p]: a horizontal grid line across
    [0, right] at each tick inside the pane, and its label right of
    [right], skipping labels too close to the pane's edges. *)
