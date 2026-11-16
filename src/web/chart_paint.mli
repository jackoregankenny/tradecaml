(** The chart's colours beyond {!Paint}: rectangle kinds, baseline and
    band fills, footprint tints and dashes. Built once per theme and DPR,
    next to the chart's {!Paint.t}. *)

open Tradecaml

type t = {
  kinds : Jsx.t array;  (** rectangle colours by kind (Candles, Profile) *)
  kind_rgba : Theme.rgba array;  (** the first 20, for WebGPU *)
  series : C2d.series_style;  (** a line chart's line and fill *)
  line_dim : Jsx.t;  (** a line chart's last-value line *)
  up_strong : Jsx.t;  (** baseline fills: strong away from the base, faint near it *)
  up_faint : Jsx.t;
  down_strong : Jsx.t;
  down_faint : Jsx.t;
  bands : Jsx.t array;  (** faint palette colours: level bands, drawing bands *)
  level : Jsx.t;  (** indicator reference levels *)
  draw_fill : Jsx.t;  (** rectangle drawings *)
  fp_up : Jsx.t array;  (** footprint cells by |delta|, faint to strong *)
  fp_down : Jsx.t array;
  dash_cross : Jsx.t;
  dash_last : Jsx.t;
  dash_level : Jsx.t;
}

val make : Theme.t -> float -> t
(** [make theme dpr]. *)
