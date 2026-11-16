(** A widget's place on the page: a root element filling its parent, and
    canvases stacked in it, bottom to top, all at the same size in device
    pixels.

    Layers let a widget repaint only what changed (the chart has three:
    background and axes, series, and the crosshair overlay). The surface
    follows its parent's size and the device pixel ratio: call {!layout}
    when {!on_resize} fires. *)

type t = private {
  root : Jsx.t;  (** the [div] holding the layers *)
  layers : Jsx.t array;  (** canvases, bottom to top *)
  min_css : float;
  mutable css_w : float;  (** size in CSS px, at least [min_css] *)
  mutable css_h : float;
  mutable dpr : float;  (** device px per CSS px, at least 1 *)
  mutable observer : Jsx.t;  (** the ResizeObserver, or null *)
}

val create : ?focusable:bool -> ?min_css:float -> parent:Jsx.t -> int -> t
(** [create ~parent n] appends a root with [n] layers to [parent]. With
    [focusable] (the default) the root takes keyboard focus and claims
    touch gestures and text selection for itself, as an interactive widget
    needs. [min_css] (default 1) bounds each side. Call {!layout} to size
    the layers. *)

val layer : t -> int -> Jsx.t

val new_layer : unit -> Jsx.t
(** A canvas styled to stack in a root (absolute, top left). *)

val replace : t -> int -> Jsx.t -> unit
(** [replace s i cv] puts [cv] where layer [i] was, removes the old one
    and sizes [cv]: e.g. to swap a Canvas 2D layer for a WebGPU one, which
    can't share a canvas. *)

val size_canvas : t -> Jsx.t -> unit
(** Give a canvas the surface's size: backing store in device px, style
    in CSS px. *)

val layout : t -> bool
(** Read the root's size and the device pixel ratio, and size every layer.
    [true] when the ratio changed (anything built per ratio, like font
    strings, is stale). *)

val on_resize : t -> (unit -> unit) -> unit
(** Call [f] when the root's size changes (a ResizeObserver). *)

val destroy : t -> unit
(** Stop observing and take the root off the page. *)
