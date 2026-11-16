(** Pointer state shared by interactive widgets: where the pointer is,
    whether it hovers the widget's active area, and the inertia of a
    flick. What a drag {i does} (pan, scale an axis, move a drawing) is the
    widget's own state machine; this module gives it the inputs.

    A pan with inertia:
    {[
      pointerdown: Pointer.press p x y
      pointermove: Pointer.record p x; pan by the movement
      pointerup:   Pointer.release p
      each frame:  if Pointer.coasting p then pan by (Pointer.coast p ts)
                   else Pointer.idle p ts
    ]} *)

type t = {
  mutable x : float;  (** CSS px, relative to the element *)
  mutable y : float;
  mutable hover : bool;  (** over the widget's active area (the widget decides) *)
  samples_t : float array;  (** recent positions, for the release velocity *)
  samples_x : float array;
  mutable sample_i : int;
  mutable vel : float;  (** coasting velocity, CSS px / ms; 0 when still *)
  mutable last_ts : float;  (** time of the last frame or release *)
}

val create : unit -> t

val pos : Jsx.t -> Jsx.t -> float * float
(** [pos el event]: the event's position in CSS px from [el]'s top left. *)

val press : t -> float -> float -> unit
(** A button went down at [x, y]: stop coasting and start sampling. *)

val record : t -> float -> unit
(** Sample the pointer's x while dragging. *)

val release : t -> unit
(** The drag ended: coast at the velocity of the last ~80 ms of movement,
    if it was fast enough. *)

val coasting : t -> bool

val coast : t -> float -> float
(** [coast p ts]: how far to move this frame (CSS px), slowing the
    velocity down exponentially (325 ms time constant) until it stops. *)

val idle : t -> float -> unit
(** Note a frame at [ts] without coasting. *)

val wheel_delta : Jsx.t -> page:float -> float * float
(** A wheel event's [deltaX, deltaY] in CSS px: line mode counts 16 px a
    line, page mode [page] px a page. *)

val on_key : Jsx.t -> (string -> bool) -> unit
(** [on_key el f]: [f key] on each keydown in [el] (which needs focus, see
    {!Surface.create}); the browser's default action is prevented when [f]
    handles it ([true]). *)
