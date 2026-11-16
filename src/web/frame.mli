(** On-demand frames, one animation loop for the whole page.

    A widget owns a {!t}: its draw callback, the dirty bits that say what
    to repaint, and its drivers (scripted animations). {!request} queues
    it; every queued widget is drawn in a single [requestAnimationFrame]
    callback, in the order it asked. When nothing is queued nothing runs,
    so idle widgets cost nothing.

    {[
      let f = Frame.create () in
      Frame.set_draw f (fun _ts ->
          if Frame.is_dirty f layer then repaint ();
          Frame.clear f;
          false (* not animating *));
      Frame.invalidate f layer
    ]} *)

type t

val create : unit -> t

val set_draw : t -> (float -> bool) -> unit
(** [draw ts] paints a frame at animation time [ts] (ms) and returns [true]
    to keep animating, which queues it again for the next frame. *)

val request : t -> unit
(** Queue a frame. Requests before it runs are merged. *)

val draw_now : t -> float -> unit
(** Draw synchronously, e.g. in a benchmark; a frame already queued still
    runs. *)

(** {2 Dirty bits}

    What changed since the last frame, in bits the widget defines, such as
    one per canvas layer. *)

val mark : t -> int -> unit
(** Set bits without queueing a frame. *)

val invalidate : t -> int -> unit
(** {!mark}, then {!request}. *)

val is_dirty : t -> int -> bool
(** Any of these bits set. *)

val clear : t -> unit

(** {2 Drivers} *)

val add_driver : t -> (float -> bool) -> unit
(** Call [d ts] before each frame until it returns [false]. *)

val run_drivers : t -> float -> bool
(** Run the drivers, newest first, dropping finished ones; [true] if any
    keeps running. For the draw callback. *)

val clear_drivers : t -> unit
