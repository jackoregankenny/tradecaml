(** The chart's Canvas 2D series renderer, the baseline against {!Gpu}:
    the same series, rectangles, bubbles and heatmap, drawn with
    {!Canvas}. *)

type series_style = {
  line : Jsx.t;
  fill_top : Jsx.t;
  fill_bottom : Jsx.t;
  filled : bool;
  width : float;  (** device px *)
}

val draw_series : Canvas.t -> series_style -> plot:Tradecaml.View.rect -> Float.Array.t -> int -> unit
(** The line chart's series: a line, filled to the plot's bottom when
    [filled]. *)

val draw_rects :
  Canvas.t -> colors:Jsx.t array -> clip:Tradecaml.View.rect -> Float.Array.t -> first:int -> count:int -> unit
(** Rectangles [first, first + count) of a {!Tradecaml.Candles} batch,
    coloured by kind, one path per kind present. *)

val draw_bubbles : Canvas.t -> colors:Jsx.t array -> Float.Array.t -> count:int -> clip:Tradecaml.View.rect -> unit
(** Trade bubbles, [x y r kind] each: a translucent disc with a rim. *)

val heatmap :
  Canvas.t -> image:Jsx.t -> Tradecaml.Book.t -> Tradecaml.View.t -> Tradecaml.View.rect -> k:int -> log:bool ->
  stops:Tradecaml.Theme.rgba array -> unit
(** The liquidity heatmap over the plot, from groups of [2^k] bars, as
    {!Gpu.heatmap} draws it: the visible depth is written into [image]
    (an ImageData-backed canvas the caller keeps) and scaled up. *)
