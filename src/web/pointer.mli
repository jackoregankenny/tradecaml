(** Pointer state for an interactive widget: where the pointer is, whether
    it is over the widget's active area, and the inertia of a flick. What a
    drag does (pan, scale an axis, move a drawing) belongs to the widget;
    this module gives it the inputs.

    A pan with inertia:
    {[
      pointerdown: Pointer.press p x y
      pointermove: Pointer.record p x; pan by the movement
      pointerup:   Pointer.release p
      each frame:  let moving = Pointer.coasting p in
                   let dx = Pointer.coast p ts in
                   if moving then pan by dx
    ]} *)

type t

val create : unit -> t

(** {2 Position} *)

val pos : Jsx.t -> Jsx.t -> float * float
(** [pos el event]: where the event happened, in CSS px from [el]'s top
    left. *)

val x : t -> float
val y : t -> float
val move : t -> float -> float -> unit

val hover : t -> bool
(** Over the active area, as the widget last decided with {!set_hover}. *)

val set_hover : t -> bool -> unit

(** {2 Flicks} *)

val press : t -> float -> float -> unit
(** A button went down at [x, y]: stop coasting, start sampling. *)

val record : t -> float -> unit
(** Sample x while dragging. *)

val release : t -> unit
(** The drag ended: coast at the speed of the last ~80 ms of movement, if
    it was fast enough. *)

val stop : t -> unit

val coasting : t -> bool

val coast : t -> float -> float
(** [coast p ts]: CSS px to move in the frame at [ts], slowing down
    exponentially (325 ms time constant); 0 when not coasting. Call it
    every frame so the first coasting frame knows its time step. *)

(** {2 Wheel and keys} *)

val wheel_delta : Jsx.t -> page:float -> float * float
(** A wheel event's [deltaX, deltaY] in CSS px: a line is 16 px, a page
    [page] px. *)

val on_key : Jsx.t -> (string -> bool) -> unit
(** [f key] on each keydown in [el] (which must take focus); the default
    action is prevented when [f] returns [true]. *)
