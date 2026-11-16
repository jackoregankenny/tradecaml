(* Everything a frame paints with, built once per theme and DPR: colour,
   font and dash values as JS strings and arrays, so frames convert
   nothing. *)

open Tradecaml

(* Font slots for the measure cache. *)
let f_axis = 0
let f_axis_bold = 1
let f_tag = 2
let f_name = 3
let f_value = 4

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
  fonts : Jsx.t array;  (* indexed by font slot *)
  dash_cross : Jsx.t;
  dash_last : Jsx.t;
  dash_none : Jsx.t;
  left : Jsx.t;
  right : Jsx.t;
  center : Jsx.t;
  middle : Jsx.t;
  series : C2d.series_style;
  kinds : Jsx.t array;  (* candle colours by Candles kind *)
  kind_rgba : Theme.rgba array;
  palette : Jsx.t array;  (* indicator line colours *)
  s_draw_fill : Jsx.t;  (* rectangles *)
  (* baseline style: strong away from the base, faint near it *)
  s_up_strong : Jsx.t;
  s_up_faint : Jsx.t;
  s_down_strong : Jsx.t;
  s_down_faint : Jsx.t;
  bands : Jsx.t array;  (* the same, faint, for level bands *)
  s_level : Jsx.t;
  dash_level : Jsx.t;
  fp_up : Jsx.t array;  (* footprint cells by delta, faint to strong *)
  fp_down : Jsx.t array;
}

(* Rectangle colours by kind: candles, volume (Candles), then the volume
   profile's value area, the rest of it, and its POC line (Profile). *)
let kind_colors (th : Theme.t) =
  let a = Theme.with_alpha and none = Theme.rgb ~a:0. 0 in
  [| th.up; th.down; a th.up 0.45; a th.down 0.45; a th.up 0.38; a th.down 0.38; a th.up 0.13;
     a th.down 0.13; a th.text_strong 0.5; a th.up 0.2; a th.down 0.2; th.background; th.grid_strong;
     th.ramp.(0); th.ramp.(1); th.ramp.(2); th.line; none; none; none |]

(* Gradient kinds (see Profile.kind_ramp): 32 levels along the theme's ramp
   in four families of opacity, kind = 100 * family + level. *)
let ramp_alpha = [| 0.85; 0.32; 0.42; 0.15 |]

let ramp_color (th : Theme.t) ~family level =
  let t = float_of_int level /. 31. in
  let mix (x : Theme.rgba) (y : Theme.rgba) u =
    { Theme.r = x.r +. ((y.r -. x.r) *. u); g = x.g +. ((y.g -. x.g) *. u); b = x.b +. ((y.b -. x.b) *. u);
      a = 1. }
  in
  let c = if t < 0.5 then mix th.ramp.(0) th.ramp.(1) (2. *. t) else mix th.ramp.(1) th.ramp.(2) ((2. *. t) -. 1.) in
  Theme.with_alpha c ramp_alpha.(family - 1)

let make (th : Theme.t) dpr =
  let c x = Jsx.str (Theme.css x) in
  let font weight size =
    Jsx.str (string_of_int weight ^ " " ^ Text.fixed 1 (size *. dpr) ^ "px " ^ th.font)
  in
  let dash a b = Jsx.arr [| Jsx.num (a *. dpr); Jsx.num (b *. dpr) |] in
  {
    s_bg = c th.background; s_grid = c th.grid; s_grid_strong = c th.grid_strong;
    s_border = c th.border; s_text = c th.text; s_text_strong = c th.text_strong;
    s_crosshair = c th.crosshair; s_label_bg = c th.label_bg; s_label_text = c th.label_text;
    s_line = c th.line; s_line_dim = c (Theme.with_alpha th.line 0.55);
    s_white = Jsx.str "#fff"; s_up = c th.up; s_down = c th.down;
    fonts = [| font 400 11.5; font 600 11.5; font 500 11.5; font 600 13.; font 500 13. |];
    dash_cross = dash 4. 4.; dash_last = dash 1. 2.; dash_none = Jsx.arr [||];
    left = Jsx.str "left"; right = Jsx.str "right"; center = Jsx.str "center"; middle = Jsx.str "middle";
    series =
      { C2d.line = c th.line; fill_top = c th.fill_top; fill_bottom = c th.fill_bottom;
        filled = th.fill_top.a > 0.; width = th.line_width *. dpr };
    kinds =
      Array.init 432 (fun k ->
          if k < 20 then c (kind_colors th).(k)
          else if k >= 100 && k mod 100 < 32 then c (ramp_color th ~family:(k / 100) (k mod 100))
          else Jsx.str "transparent");
    kind_rgba = kind_colors th;
    palette = Array.map c th.palette;
    s_draw_fill = c (Theme.with_alpha th.line 0.12);
    s_up_strong = c (Theme.with_alpha th.up 0.28); s_up_faint = c (Theme.with_alpha th.up 0.03);
    s_down_strong = c (Theme.with_alpha th.down 0.28); s_down_faint = c (Theme.with_alpha th.down 0.03);
    bands = Array.map (fun p -> c (Theme.with_alpha p 0.07)) th.palette;
    s_level = c (Theme.with_alpha th.text 0.55);
    dash_level = dash 3. 3.;
    fp_up = Array.init 8 (fun k -> c (Theme.with_alpha th.up (0.08 +. (0.07 *. float_of_int k))));
    fp_down = Array.init 8 (fun k -> c (Theme.with_alpha th.down (0.08 +. (0.07 *. float_of_int k))));
  }

(* The heatmap's 256-entry colour table for Canvas 2D, kept for the last
   theme's stops. *)
let lut = ref ([||], ([||] : Theme.rgba array))

let heat_lut (th : Theme.t) =
  if Array.length (fst !lut) > 0 && snd !lut == th.heat then fst !lut
  else begin
    let at = [| 0.; 0.1; 0.32; 0.58; 0.82; 1. |] in
    let l =
      Array.init 256 (fun b ->
          let v = float_of_int b /. 255. in
          let s = ref 1 in
          while !s < 5 && v > at.(!s) do incr s done;
          let a = th.heat.(!s - 1) and c = th.heat.(!s) in
          let u = if b = 0 then 0. else (v -. at.(!s - 1)) /. (at.(!s) -. at.(!s - 1)) in
          let mix x y = x +. ((y -. x) *. u) in
          let ch x = Float.round (Float.min 1. (Float.max 0. x) *. 255.) in
          let alpha = if b = 0 then 0. else mix a.a c.a in
          (* Little-endian RGBA in one Uint32. *)
          ch (mix a.r c.r) +. (ch (mix a.g c.g) *. 256.) +. (ch (mix a.b c.b) *. 65536.)
          +. (ch alpha *. 16777216.))
    in
    lut := (l, th.heat);
    l
  end

