@@ portable

(** The visible data window and the pixel rectangle it maps onto. *)

type t = {
  mutable x0 : float;
  mutable x1 : float;
  mutable y0 : float;  (** bottom *)
  mutable y1 : float;  (** top *)
}

type rect = {
  mutable left : float;
  mutable top : float;
  mutable width : float;
  mutable height : float;
}

val create : unit -> t
val rect : unit -> rect
val span_x : t -> float
val span_y : t -> float

val px : t -> rect -> float -> float
(** Data x to pixel x. *)

val py : t -> rect -> float -> float
val x_of_px : t -> rect -> float -> float
val y_of_px : t -> rect -> float -> float
val log_y : float -> float
(** [log y] for [y > 0], [nan] otherwise: the log price scale's transform. *)

val pan_x : t -> float -> unit
val pan_y : t -> float -> unit

val zoom_x : t -> anchor:float -> factor:float -> unit
(** [factor] > 1 zooms out; [anchor] stays fixed on screen. *)

val zoom_y : t -> anchor:float -> factor:float -> unit
