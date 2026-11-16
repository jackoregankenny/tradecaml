(* The chart's colours beyond Paint: rectangle kinds, baseline and band
   fills, footprint tints and the chart's dashes. Built with Paint, once
   per theme and DPR. *)

open Tradecaml

type t = {
  kinds : Jsx.t array;  (* rectangle colours by kind (Candles, Profile) *)
  kind_rgba : Theme.rgba array;  (* the first 20, for WebGPU *)
  series : C2d.series_style;  (* a line chart's line and fill *)
  line_dim : Jsx.t;  (* a line chart's last-value line *)
  up_strong : Jsx.t;  (* baseline fills: strong away from the base, faint near it *)
  up_faint : Jsx.t;
  down_strong : Jsx.t;
  down_faint : Jsx.t;
  bands : Jsx.t array;  (* faint palette colours: level bands, drawing bands *)
  level : Jsx.t;  (* indicator reference levels *)
  draw_fill : Jsx.t;  (* rectangle drawings *)
  fp_up : Jsx.t array;  (* footprint cells by |delta|, faint to strong *)
  fp_down : Jsx.t array;
  dash_cross : Jsx.t;
  dash_last : Jsx.t;
  dash_level : Jsx.t;
}

(* Candles and volume (Candles), the volume profile's value area, the rest
   of it and its POC (Profile), then the heatmap ladder and the line. *)
let kind_colors (th : Theme.t) =
  let a = Theme.with_alpha and none = Theme.rgb ~a:0. 0 in
  [| th.up; th.down; a th.up 0.45; a th.down 0.45; a th.up 0.38; a th.down 0.38; a th.up 0.13;
     a th.down 0.13; a th.text_strong 0.5; a th.up 0.2; a th.down 0.2; th.background; th.grid_strong;
     th.ramp.(0); th.ramp.(1); th.ramp.(2); th.line; none; none; none |]

let mix (x : Theme.rgba) (y : Theme.rgba) u =
  { Theme.r = x.r +. ((y.r -. x.r) *. u); g = x.g +. ((y.g -. x.g) *. u); b = x.b +. ((y.b -. x.b) *. u); a = 1. }

(* Gradient kinds (Profile.kind_ramp): kind = 100 * family + level, 32
   levels along the theme's ramp in four families of opacity. *)
let ramp_alpha = [| 0.85; 0.32; 0.42; 0.15 |]

let ramp_color (th : Theme.t) ~family level =
  let u = float_of_int level /. 31. in
  let c = if u < 0.5 then mix th.ramp.(0) th.ramp.(1) (2. *. u) else mix th.ramp.(1) th.ramp.(2) ((2. *. u) -. 1.) in
  Theme.with_alpha c ramp_alpha.(family - 1)

let kinds th rgba =
  Array.init 432 (fun k ->
      if k < 20 then Paint.css rgba.(k)
      else if k >= 100 && k mod 100 < 32 then Paint.css (ramp_color th ~family:(k / 100) (k mod 100))
      else Jsx.str "transparent")

let tints (c : Theme.rgba) = Array.init 8 (fun k -> Paint.css (Theme.with_alpha c (0.08 +. (0.07 *. float_of_int k))))

let make (th : Theme.t) dpr =
  let a c alpha = Paint.css (Theme.with_alpha c alpha) and rgba = kind_colors th in
  {
    kinds = kinds th rgba; kind_rgba = rgba;
    series =
      { C2d.line = Paint.css th.line; fill_top = Paint.css th.fill_top; fill_bottom = Paint.css th.fill_bottom;
        filled = th.fill_top.a > 0.; width = th.line_width *. dpr };
    line_dim = a th.line 0.55;
    up_strong = a th.up 0.28; up_faint = a th.up 0.03; down_strong = a th.down 0.28; down_faint = a th.down 0.03;
    bands = Array.map (fun p -> a p 0.07) th.palette; level = a th.text 0.55; draw_fill = a th.line 0.12;
    fp_up = tints th.up; fp_down = tints th.down;
    dash_cross = Paint.dash ~dpr 4. 4.; dash_last = Paint.dash ~dpr 1. 2.; dash_level = Paint.dash ~dpr 3. 3.;
  }
