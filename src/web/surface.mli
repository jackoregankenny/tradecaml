(** A widget's place on the page: a root element filling its parent, with
    canvases stacked in it bottom to top, all the same size in device
    pixels.

    Separate layers let a widget repaint only what changed (the chart has
    three: background and axes, series, and the crosshair overlay). Call
    {!layout} once after {!create} and again whenever {!on_resize} fires. *)

type t

val create : ?focusable:bool -> ?min_css:float -> parent:Jsx.t -> int -> t
(** [create ~parent n] appends a root with [n] layers to [parent]. With
    [focusable] (the default) the root takes keyboard focus and claims touch
    gestures and text selection, as an interactive widget needs. [min_css]
    (default 1) is the smallest width and height used. *)

val root : t -> Jsx.t
val layer : t -> int -> Jsx.t

val width : t -> float
(** In CSS px, as of the last {!layout}. *)

val height : t -> float

val dpr : t -> float
(** Device px per CSS px, at least 1. *)

val px_width : t -> float
(** Every layer's width in device px, as of the last {!layout}: what to
    clear and draw across, without reading the canvas back. *)

val px_height : t -> float

val layout : t -> bool
(** Read the root's size and the device pixel ratio and size every layer
    to match: exactly the root's device pixels where the browser reports
    them, else its CSS size times the ratio, rounded. [true] when the ratio
    changed, so anything built for it (font strings, line widths) is
    stale. *)

val on_resize : t -> (unit -> unit) -> unit
(** Call [f] whenever the root changes size, or (where the browser can
    tell) its device pixels do at the same CSS size, as when the window
    moves to a monitor with another ratio. A second call replaces the
    first. *)

val new_layer : unit -> Jsx.t
(** A canvas styled for stacking, not yet on the page: see {!replace}. *)

val replace : t -> int -> Jsx.t -> unit
(** Put [cv] in place of layer [i] and size it. A layer can't switch
    between Canvas 2D and WebGPU, so a renderer switch takes a new canvas. *)

val destroy : t -> unit
(** Stop observing and take the root off the page. *)
