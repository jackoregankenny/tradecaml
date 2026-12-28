(** The chart's WebGPU series renderer: instanced rectangles, anti-aliased
    capsule lines with gradient fills, trade bubbles and the liquidity
    heatmap, drawn into one render pass a frame. {!C2d} draws the same
    things in Canvas 2D.

    The page holds one device and one set of pipelines, requested on the
    first {!create} and shared by every canvas; each canvas has its own
    context and buffers. Coordinates are device pixels. *)

open Tradecaml

type t
(** One canvas's context and buffers. *)

val create : Jsx.t -> ((t, string) result -> unit) -> unit
(** Configure [canvas] for WebGPU, always asynchronously; [Error] when
    WebGPU is unavailable or its setup failed (the next call tries
    again). *)

val on_lost : t -> (unit -> unit) -> unit
(** Called once if the device is lost (a driver reset, a GPU unplugged):
    the canvas is dead, and a new {!create} requests a new device. *)

val destroy : t -> unit
(** Free the canvas's buffers and unconfigure it; the device stays. *)

(** {2 Frames}

    The draws below go into the canvas's current frame, between
    {!begin_frame} and {!end_frame}. *)

val begin_frame : t -> unit
(** Start a frame's single render pass, clearing the canvas. *)

val end_frame : t -> unit
(** End the pass and submit it. *)

type batches = (Float.Array.t -> int -> int -> View.rect -> unit) -> unit
(** Rectangle batches by iterator: [batches emit] calls
    [emit rects first count clip] once per batch, [rects] holding
    {!Candles} rectangles. *)

val rects : ?top:bool -> t -> colors:Theme.rgba array -> batches -> unit
(** Every batch of the frame in one buffer, each clipped to its rect,
    coloured by kind from [colors]. Call once a frame, and once more with
    [~top:true] for rectangles over the lines. *)

val line :
  t -> color:Theme.rgba -> width:float -> ?fill:Theme.rgba * Theme.rgba -> ?base:float ->
  clip:View.rect -> Float.Array.t -> int -> unit
(** A {!Lod} polyline of [n] points, [width] px wide, with an optional
    gradient fill (top and bottom colours over [clip]) down to y = [base],
    by default the bottom of [clip]. *)

val bubbles : t -> colors:Theme.rgba array -> Float.Array.t -> count:int -> clip:View.rect -> unit
(** Trade bubbles, [x y r kind] each. *)

val forget_book : t -> unit
val heatmap :
  t -> Book.t -> View.t -> View.rect -> k:int -> log:bool -> stops:Theme.rgba array -> unit
(** The heatmap over the plot for the view (bars on x), from groups of
    [2^k] bars, coloured along the six [stops]. Columns already on the GPU
    are kept between frames. *)
