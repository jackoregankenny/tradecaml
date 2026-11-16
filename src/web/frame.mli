(** On-demand frame scheduling, shared by every widget on the page.

    A widget owns one {!t}: a draw callback, the dirty bits it uses to know
    what to repaint, and the drivers (scripted animations) that run before
    each of its frames. {!request} puts it in the page's queue; all queued
    widgets are drawn in one [requestAnimationFrame] callback, in the order
    they asked. Nothing is scheduled while every widget is idle, so a page
    of idle widgets costs nothing.

    {[
      let f = Frame.create () in
      Frame.set_draw f (fun ts -> draw (Frame.dirty f); Frame.clear f; false);
      Frame.invalidate f 1   (* mark bit 1 dirty and schedule a frame *)
    ]} *)

type t

val create : unit -> t
(** An idle client whose draw callback does nothing; see {!set_draw}. *)

val set_draw : t -> (float -> bool) -> unit
(** [set_draw f draw]: [draw ts] paints a frame at [requestAnimationFrame]
    time [ts] and returns [true] to keep animating (it is queued again for
    the next frame). *)

val request : t -> unit
(** Schedule [f] for the next frame. It is queued at most once. *)

val draw_now : t -> float -> unit
(** Run the draw callback synchronously, queueing [f] for the next frame
    if it keeps animating. A frame already queued still runs. *)

(** {2 Dirty bits}

    What changed since the last frame, as bits the widget defines (e.g. one
    per canvas layer). The draw callback reads and clears them. *)

val mark : t -> int -> unit
(** Set bits without scheduling a frame. *)

val invalidate : t -> int -> unit
(** {!mark} then {!request}. *)

val dirty : t -> int
val is_dirty : t -> int -> bool
(** [is_dirty f bits]: any of [bits] set. *)

val clear : t -> unit

(** {2 Drivers} *)

val add_driver : t -> (float -> bool) -> unit
(** Call [d ts] before each of [f]'s frames until it returns [false].
    Schedules a frame. *)

val run_drivers : t -> float -> bool
(** Run (and prune) the drivers, newest first; [true] if any keeps running. *)

val clear_drivers : t -> unit
