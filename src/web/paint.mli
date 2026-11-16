(** What a frame paints with, built once per theme and device pixel ratio
    (see {!make}): colours, fonts, dashes and text alignments as ready JS
    values, so a frame converts no strings. The chart rebuilds it on a
    theme or DPR change; other widgets can share one per page.

    Colours come from {!Tradecaml.Theme}; fonts are sized for the DPR, so a
    canvas in device pixels draws them at the theme's CSS size. *)

open Tradecaml

(** {2 Font slots}

    Indexes into {!t.fonts}, also the keys of {!C2d}'s text measure cache. *)

val f_axis : int
(** Axis labels, 11.5 px. *)

val f_axis_bold : int
(** Strong axis labels (day boundaries). *)

val f_tag : int
(** Value tags on the axes. *)

val f_name : int
(** The legend's title, 13 px. *)

val f_value : int
(** Legend values. *)

type t = {
  s_bg : Jsx.t;
  s_grid : Jsx.t;
  s_grid_strong : Jsx.t;
  s_border : Jsx.t;
  s_text : Jsx.t;
  s_text_strong : Jsx.t;
  s_crosshair : Jsx.t;
  s_label_bg : Jsx.t;
  s_label_text : Jsx.t;
  s_line : Jsx.t;
  s_line_dim : Jsx.t;
  s_white : Jsx.t;
  s_up : Jsx.t;
  s_down : Jsx.t;
  fonts : Jsx.t array;  (** indexed by font slot *)
  dash_cross : Jsx.t;
  dash_last : Jsx.t;
  dash_none : Jsx.t;
  left : Jsx.t;
  right : Jsx.t;
  center : Jsx.t;
  middle : Jsx.t;
  series : C2d.series_style;
  kinds : Jsx.t array;  (** candle colours by Candles kind *)
  kind_rgba : Theme.rgba array;
  palette : Jsx.t array;  (** indicator line colours *)
  s_draw_fill : Jsx.t;  (** rectangles *)
  s_up_strong : Jsx.t;  (** baseline style: strong away from the base, faint near it *)
  s_up_faint : Jsx.t;
  s_down_strong : Jsx.t;
  s_down_faint : Jsx.t;
  bands : Jsx.t array;  (** the same, faint, for level bands *)
  s_level : Jsx.t;
  dash_level : Jsx.t;
  fp_up : Jsx.t array;  (** footprint cells by delta, faint to strong *)
  fp_down : Jsx.t array;
}

val make : Theme.t -> float -> t
(** [make theme dpr]. *)

val kind_colors : Theme.t -> Theme.rgba array
(** Rectangle colours by kind, as {!t.kind_rgba}: candles and volume
    ({!Tradecaml.Candles}), the volume profile's value area, the rest of it
    and its POC line ({!Tradecaml.Profile}), then the heatmap ladder. *)

val heat_lut : Theme.t -> float array
(** The heatmap's colour ramp as 256 little-endian RGBA words (as floats,
    for a [Uint32Array]), by depth byte. Cached for the last theme. *)
