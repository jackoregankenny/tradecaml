(** A horizontal band of a plot with its own y scale, ticks and labels.

    Panes stack top to bottom by weight and share the x axis: a chart
    copies its view's x range into each pane's {!t.yv} every frame (see
    {!follow}) and scales y per pane. Separators between panes can be
    dragged to move weight from one to its neighbour ({!resize}). All
    geometry is in device px. *)

open Tradecaml

type t = {
  rect : View.rect;  (** where the pane is, device px *)
  yv : View.t;  (** its view: x from the plot's, y its own *)
  mutable weight : float;  (** share of the stack's height *)
  mutable ticks : Ticks.numeric;
  mutable labels : string array;  (** one per tick, rebuilt only when ticks change *)
}

val create : ?rect:View.rect -> ?yv:View.t -> float -> t
(** [create weight], on a fresh rect and view unless given (the chart's
    price pane shares its model's). *)

(** {2 Scale} *)

val follow : t -> View.t -> unit
(** Take [v]'s x range. *)

val set_y : t -> lo:float -> hi:float -> dpr:float -> unit
(** Show [lo, hi] exactly (e.g. RSI's 0–100), and retick. *)

val fit : t -> lo:float -> hi:float -> dpr:float -> unit
(** Show [lo, hi] with 10% headroom each side ([-1, 1] when empty, a
    small span around a constant), and retick. *)

val retick : t -> lo:float -> hi:float -> height_css:float -> unit
(** About one tick per 30 CSS px; labels are reformatted only when the
    ticks change. *)

val label_decimals : t -> int
(** Decimals for a value read off this pane (the crosshair's tag, a
    legend): one more than its ticks, at least 2. *)

(** {2 Stacking} *)

val stack : t list -> total:float -> unit
(** Lay panes out top to bottom from y = 0 over [total] device px, by
    weight, 1 px apart; the last takes what rounding leaves. *)

val bottom : t list -> float
(** The lowest pane's bottom edge. *)

val separator_at : t array -> y:float -> dpr:float -> int
(** The separator within 3 CSS px of [y] (CSS px): [k] for the line under
    pane [k], or [-1]. *)

val resize : t array -> above:int -> float -> min_h:float -> unit
(** [resize ps ~above dy ~min_h] moves the separator under pane [above]
    by [dy] device px, keeping both neighbours at least [min_h] tall. *)

val contains : t -> float -> bool
(** [y] (device px) is inside a non-empty pane. *)

(** {2 Drawing} *)

val draw_grid :
  C2d.t -> Paint.t -> dpr:float -> right:float -> View.t -> View.rect -> float array -> string array -> unit
(** [draw_grid c paint ~dpr ~right yv r values labels]: a horizontal grid
    line across [0, right] at each value inside [r] (mapped by [yv]), and
    its label right of [right], skipping labels too close to the edges. *)
