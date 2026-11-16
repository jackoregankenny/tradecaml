open Tradecaml

type t = {
  bg : Jsx.t;
  grid : Jsx.t;
  grid_strong : Jsx.t;
  border : Jsx.t;
  text : Jsx.t;
  text_strong : Jsx.t;
  crosshair : Jsx.t;
  label_bg : Jsx.t;
  label_text : Jsx.t;
  line : Jsx.t;
  up : Jsx.t;
  down : Jsx.t;
  white : Jsx.t;
  palette : Jsx.t array;
  fonts : Jsx.t array;
  no_dash : Jsx.t;
  left : Jsx.t;
  right : Jsx.t;
  center : Jsx.t;
  middle : Jsx.t;
}

let f_axis = 0
let f_axis_bold = 1
let f_tag = 2
let f_name = 3
let f_value = 4

let css x = Jsx.str (Theme.css x)
let dash ~dpr a b = Jsx.arr [| Jsx.num (a *. dpr); Jsx.num (b *. dpr) |]

(* In slot order. *)
let fonts (th : Theme.t) dpr =
  let font weight size = Jsx.str (string_of_int weight ^ " " ^ Text.fixed 1 (size *. dpr) ^ "px " ^ th.font) in
  [| font 400 11.5; font 600 11.5; font 500 11.5; font 600 13.; font 500 13. |]

let make (th : Theme.t) dpr =
  {
    bg = css th.background; grid = css th.grid; grid_strong = css th.grid_strong; border = css th.border;
    text = css th.text; text_strong = css th.text_strong; crosshair = css th.crosshair;
    label_bg = css th.label_bg; label_text = css th.label_text; line = css th.line;
    up = css th.up; down = css th.down; white = Jsx.str "#fff"; palette = Array.map css th.palette;
    fonts = fonts th dpr; no_dash = Jsx.arr [||];
    left = Jsx.str "left"; right = Jsx.str "right"; center = Jsx.str "center"; middle = Jsx.str "middle";
  }
