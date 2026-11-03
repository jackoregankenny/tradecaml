(* Visual themes. Colours are straight (non-premultiplied) RGBA in 0..1. *)

type rgba = { r : float; g : float; b : float; a : float }

let rgb ?(a = 1.) hex =
  {
    r = float_of_int ((hex lsr 16) land 0xff) /. 255.;
    g = float_of_int ((hex lsr 8) land 0xff) /. 255.;
    b = float_of_int (hex land 0xff) /. 255.;
    a;
  }

let with_alpha c a = { c with a }

let css c =
  let ch v = string_of_int (int_of_float (Float.round (v *. 255.))) in
  "rgba(" ^ ch c.r ^ "," ^ ch c.g ^ "," ^ ch c.b ^ "," ^ Text.fixed 3 c.a ^ ")"

type t = {
  name : string;
  background : rgba;
  grid : rgba;
  grid_strong : rgba;  (* day/month/year boundaries *)
  border : rgba;
  text : rgba;
  text_strong : rgba;
  crosshair : rgba;
  label_bg : rgba;
  label_text : rgba;
  line : rgba;
  line_width : float;  (* CSS px *)
  fill_top : rgba;
  fill_bottom : rgba;
  up : rgba;
  down : rgba;
  palette : rgba array;  (* indicator lines, assigned in order *)
  ramp : rgba array;  (* three stops for gradients: TPO time, profile heat *)
  heat : rgba array;  (* six stops for the liquidity heatmap, empty to hottest *)
  font : string;
}

let font_stack =
  "-apple-system, BlinkMacSystemFont, \"SF Pro Text\", Inter, \"Segoe UI\", Roboto, \
   \"Helvetica Neue\", sans-serif"

let dark =
  let line = rgb 0x4f8cff in
  {
    name = "dark";
    background = rgb 0x0c0f15;
    grid = rgb ~a:0.045 0xffffff;
    grid_strong = rgb ~a:0.085 0xffffff;
    border = rgb ~a:0.09 0xffffff;
    text = rgb 0x7d8699;
    text_strong = rgb 0xc9cfdb;
    crosshair = rgb ~a:0.42 0x9aa4b8;
    label_bg = rgb 0x2a303c;
    label_text = rgb 0xe8ecf3;
    line;
    line_width = 1.75;
    fill_top = with_alpha line 0.26;
    fill_bottom = with_alpha line 0.0;
    up = rgb 0x2ebd85;
    down = rgb 0xf0616d;
    palette =
      [| rgb 0xf5a524; rgb 0x4f8cff; rgb 0xc084fc; rgb 0x22d3ee; rgb 0xf472b6; rgb 0xa3e635 |];
    ramp = [| rgb 0x3b82f6; rgb 0x8b5cf6; rgb 0xec4899 |];
    heat =
      [| rgb ~a:0. 0x0b1438; rgb ~a:0.6 0x13235f; rgb ~a:0.85 0x3b82f6; rgb ~a:0.92 0x8b5cf6;
         rgb ~a:0.96 0xec4899; rgb 0xffe7c4 |];
    font = font_stack;
  }

let light =
  let line = rgb 0x2962ff in
  {
    name = "light";
    background = rgb 0xffffff;
    grid = rgb ~a:0.055 0x0f172a;
    grid_strong = rgb ~a:0.1 0x0f172a;
    border = rgb ~a:0.1 0x0f172a;
    text = rgb 0x6b7385;
    text_strong = rgb 0x1d2433;
    crosshair = rgb ~a:0.45 0x5b6477;
    label_bg = rgb 0x1f2633;
    label_text = rgb 0xffffff;
    line;
    line_width = 1.75;
    fill_top = with_alpha line 0.17;
    fill_bottom = with_alpha line 0.0;
    up = rgb 0x089981;
    down = rgb 0xe5414f;
    palette =
      [| rgb 0xe8890c; rgb 0x2962ff; rgb 0x9333ea; rgb 0x0891b2; rgb 0xdb2777; rgb 0x65a30d |];
    ramp = [| rgb 0x2563eb; rgb 0x7c3aed; rgb 0xdb2777 |];
    heat =
      [| rgb ~a:0. 0xdbe7ff; rgb ~a:0.55 0xc7d7fe; rgb ~a:0.8 0x60a5fa; rgb ~a:0.9 0x7c3aed;
         rgb ~a:0.95 0xdb2777; rgb 0xf59e0b |];
    font = font_stack;
  }
