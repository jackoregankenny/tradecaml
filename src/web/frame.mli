(** On-demand frames, one animation loop for the whole page.

    A widget owns a {!t}: its draw callback, the dirty bits that say what
    to repaint, and its drivers (scripted animations). {!request} queues
    it; every queued widget is drawn in a single [requestAnimationFrame]
    callback, in the order it asked. When nothing is queued nothing runs,
    so idle widgets cost nothing.

    Each frame of a widget runs its drivers, takes its dirty bits (leaving
    none set), and calls [draw ts dirty]:

    {[
      let f = Frame.create () in
      Frame.set_draw f (fun _ts dirty ->
          if dirty land layer <> 0 then repaint ();
          false (* not animating *));
      Frame.invalidate f layer
    ]} *)

type t

val create : unit -> t

val set_draw : t -> (float -> int -> bool) -> unit
(** [draw ts dirty] paints a frame at animation time [ts] (ms), [dirty]
    being the bits marked since the last one, and returns [true] to keep
    animating, which queues it again for the next frame. Bits marked
    while it draws are kept for that next frame. *)

val request : t -> unit
(** Queue a frame. Requests before it runs are merged. *)

val draw_now : t -> float -> unit
(** Draw synchronously, e.g. in a benchmark; a frame already queued still
    runs. *)

val cancel : t -> unit
(** For good: a frame already queued does nothing, and requests, marks
    and drivers are ignored from now on. Call it when the widget is
    destroyed. *)

(** {2 Dirty bits}

    What changed since the last frame, in bits the widget defines, such as
    one per canvas layer. *)

val mark : t -> int -> unit
(** Set bits without queueing a frame. *)

val invalidate : t -> int -> unit
(** {!mark}, then {!request}. *)

(** {2 Drivers} *)

val add_driver : t -> (float -> bool) -> unit
(** Call [d ts] at the start of each frame until it returns [false]; the
    widget keeps getting frames while one runs. *)

val driving : t -> bool
(** A driver is still running, as of this frame's start. *)
