(** Canvas 2D for widgets: thin bindings, a text-width cache, and clipped
    polylines. Coordinates are device pixels. Colours, fonts and dash
    patterns are JS values built once (see {!Paint}), so a frame converts
    no strings. *)

type t
(** A [CanvasRenderingContext2D]. *)

val get : Jsx.t -> t
(** The context of a canvas element, with alpha. *)

(** {2 State} *)

val fill_style : t -> Jsx.t -> unit
val stroke_style : t -> Jsx.t -> unit
val font : t -> Jsx.t -> unit
val line_width : t -> float -> unit
val text_align : t -> Jsx.t -> unit
val text_baseline : t -> Jsx.t -> unit
val set_dash : t -> Jsx.t -> unit
val save : t -> unit
val restore : t -> unit

(** {2 Drawing} *)

val clear : t -> float -> float -> unit
(** [clear c w h] clears [0, w] x [0, h]. *)

val fill_rect : t -> float -> float -> float -> float -> unit
val begin_path : t -> unit
val move_to : t -> float -> float -> unit
val line_to : t -> float -> float -> unit
val close_path : t -> unit
val rect : t -> float -> float -> float -> float -> unit
val stroke : t -> unit
val fill : t -> unit
val clip : t -> unit
val fill_text : t -> string -> float -> float -> unit

val halo_text : t -> halo:Jsx.t -> width:float -> string -> float -> float -> unit
(** Text outlined [width] px in [halo] (the background), then filled:
    legible over lines and bars. *)

val round_rect : t -> float -> float -> float -> float -> float -> unit
(** A filled rectangle with corner radius [r], as a new path. *)

val arc : t -> float -> float -> float -> unit
(** [arc c x y r] adds a full circle to the current path. *)

val circle : t -> float -> float -> float -> unit
(** A circle as a new path, for {!fill} or {!stroke}. *)

val global_alpha : t -> float -> unit

val smoothing : t -> bool -> unit
(** Whether scaled images are smoothed. *)

val draw_image : t -> Jsx.t -> float -> float -> float -> float -> unit
(** [draw_image c image x y w h] scales [image] (a canvas, image or
    bitmap) into the rectangle. *)

val hline : t -> float -> float -> float -> unit
(** [hline c x0 x1 y] adds a horizontal segment centred on its device
    pixel row, so a 1 px stroke is crisp. *)

val vline : t -> float -> float -> float -> unit
(** [vline c x y0 y1]: the vertical counterpart. *)

val clipped : t -> Tradecaml.View.rect -> (unit -> unit) -> unit
(** Run [f] with drawing clipped to [r]. *)

(** {2 Polylines}

    Points as {!Tradecaml.Lod} produces them: [n] (x, y) pairs, with
    breaks starting a new subpath. *)

val draw_line : t -> color:Jsx.t -> width:float -> clip:Tradecaml.View.rect -> Float.Array.t -> int -> unit
(** A round-joined line, clipped. Fewer than two points draw nothing. *)

val draw_area :
  t -> line:Jsx.t -> width:float -> fill_top:Jsx.t -> fill_bottom:Jsx.t -> base:float ->
  clip:Tradecaml.View.rect -> Float.Array.t -> int -> unit
(** A line with a fill from it to y = [base], shaded from [fill_top] at
    the top of [clip] to [fill_bottom] at its bottom. *)

(** {2 Text widths}

    [measureText] is a layout call, and axis labels repeat frame after
    frame: a direct-mapped table keyed by (font slot, text) keeps their
    widths. *)

type measure

val measure_cache : unit -> measure

val clear_measures : measure -> unit
(** Forget every width, as when the fonts change. *)

val measure : measure -> t -> font:int -> string -> float
(** The width of [s] in the font currently set on [c], which [font]
    names (a {!Paint} font slot). *)

type layer = { surface : Surface.t; ctx : t }
(** A widget surface and its 2D context. *)
