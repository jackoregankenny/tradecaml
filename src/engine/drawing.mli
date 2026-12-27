@@ portable

(* The public Fibonacci levels are a mutable array, also read by shapes and hit. *)

(** Drawings on the price pane: trend lines, rays, horizontal and vertical
    lines, rectangles and Fibonacci retracements.

    Anchors are (time, price), as on TradingView, so a drawing stays on the
    same bars when history is loaded on the left, and can reach past the
    last bar. Geometry and hit-testing come from the {!Model}, in the price
    pane's device pixels. *)

type kind = Trend | Ray | Hline | Vline | Rect | Fib

type anchor = { mutable time : float; mutable price : float }

type t = private { kind : kind; a : anchor; b : anchor; id : int }
(** [Hline] uses only [a.price], [Vline] only [a.time]. *)

val create : kind -> time:float -> price:float -> t
(** Both anchors at the given point; move [b] while placing. *)

val anchors : kind -> int
(** Points needed to place one: 1 for horizontal and vertical lines, else 2. *)

val name : kind -> string
val of_name : string -> kind option

val fib_levels : float array @@ nonportable
(** 0, 0.236, 0.382, 0.5, 0.618, 0.786 and 1. *)

val fib_price : t -> float -> float
(** Price of a Fibonacci level: 1 at the first anchor, 0 at the second. *)

(** {2 Screen geometry} *)

type shape =
  | Seg of float * float * float * float
  | Box of float * float * float * float  (** x0 y0 x1 y1, filled *)
  | Level of { x0 : float; x1 : float; y : float; level : float; price : float; index : int }
  | Band of { x0 : float; x1 : float; y0 : float; y1 : float; index : int }
      (** Fill between Fibonacci levels [index] and [index + 1]. *)

val shapes : Model.t -> t -> shape list @@ nonportable
(** What to draw. Rays run to the edge of the plot; horizontal and vertical
    lines span it. *)

val handles : Model.t -> t -> (float * float) array
(** Where the anchors can be grabbed, kept inside the plot. *)

type hit = Handle of t * int  (** anchor 0 ([a]) or 1 ([b]) *) | Body of t

val hit : Model.t -> t list -> x:float -> y:float -> tol:float -> hit option @@ nonportable
(** What a pointer at device pixel (x, y) is over: the topmost (last)
    drawing first, handles before bodies, within [tol] pixels. Rectangles
    count anywhere inside. *)

(** {2 Editing} *)

val point : Model.t -> x:float -> y:float -> magnet:bool -> anchor
(** The anchor under device pixel (x, y): time snapped to the bar under it
    (lines: unsnapped), and with [magnet] the price snapped to the nearest of
    the bar's open, high, low and close on screen. *)

val set : anchor -> anchor -> unit
(** [set dst src] *)

val copy : anchor -> anchor

val translate : Model.t -> t -> a0:anchor -> b0:anchor -> dx:float -> dy:float -> unit
(** Place [d] at its original anchors [a0], [b0] moved by [dx] in x units
    (rounded to whole bars on a bar axis) and [dy] in view y units (log
    units on a log scale). *)

(** {2 Saving} *)

val to_string : t list -> string
(** One drawing per line: ["kind time price time price"]. *)

val of_string : string -> t list
(** Inverse of {!to_string}; malformed lines are skipped. *)
