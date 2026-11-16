(* A sparkline, and the pattern every widget follows: a Surface for the
   canvas, a Frame client to draw on the page's animation loop, and Paint
   rebuilt when the theme or the pixel ratio changes. The drawing itself
   is [draw], which any widget can call into a rect of its own canvas. *)

open Tradecaml

(* ---- Drawing into a rect ----

   Scratch shared by every call: drawing is synchronous, so one set does,
   and a page of sparklines allocates nothing per frame. *)

let view = View.create ()
let plot = View.rect ()
let range = Series.range ()
let lod = Lod.out ()

(* The series' extent, with 5% headroom above and below. *)
let fit s =
  Series.minmax s 0 (Series.length s) range;
  let lo = range.lo and hi = range.hi in
  let pad = 0.05 *. if hi -. lo > 1e-12 then hi -. lo else Float.max 1e-9 (Float.abs hi *. 0.02) in
  view.x0 <- Series.x s 0;
  view.x1 <- Series.last_x s;
  view.y0 <- lo -. pad;
  view.y1 <- hi +. pad

(* The line's rect: [r] less the last-value dot's radius all round. *)
let inset (r : View.rect) ~dpr =
  let d = Float.round (3. *. dpr) in
  plot.left <- r.left +. d;
  plot.top <- r.top +. d;
  plot.width <- Float.max 1. (r.width -. (2. *. d));
  plot.height <- Float.max 1. (r.height -. (2. *. d))

let last_dot c (p : Paint.t) ~dpr s =
  Canvas.circle c (View.px view plot (Series.last_x s)) (View.py view plot (Series.last_y s)) (2.5 *. dpr);
  Canvas.fill_style c p.line;
  Canvas.fill c;
  Canvas.line_width c dpr;
  Canvas.stroke_style c p.bg;
  Canvas.stroke c

(* Lod reduces the series to at most four points per pixel column. *)
let draw c (p : Paint.t) ~dpr ~width (r : View.rect) s =
  if Series.length s >= 2 then begin
    fit s;
    inset r ~dpr;
    Lod.compute s view plot lod;
    Canvas.draw_line c ~color:p.line ~width ~clip:r (Lod.points lod) (Lod.length lod);
    last_dot c p ~dpr s
  end

(* ---- The widget: one canvas, one sparkline ---- *)

type t = {
  surface : Surface.t;
  ctx : Canvas.t;
  fr : Frame.t;
  mutable series : Series.t;
  mutable theme : Theme.t;
  mutable paint : Paint.t;
  rect : View.rect;  (* the whole canvas, device px *)
}

let line_width t = Float.max 1. (t.theme.line_width *. 0.75 *. Surface.dpr t.surface)

(* One layer, so no dirty bits: a frame is always a full redraw. *)
let repaint t =
  t.rect.width <- Surface.px_width t.surface;
  t.rect.height <- Surface.px_height t.surface;
  Canvas.clear t.ctx t.rect.width t.rect.height;
  draw t.ctx t.paint ~dpr:(Surface.dpr t.surface) ~width:(line_width t) t.rect t.series

let changed t = Frame.request t.fr
let restyle t = t.paint <- Paint.make t.theme (Surface.dpr t.surface)

let layout t =
  if Surface.layout t.surface then restyle t;
  changed t

let create ?(theme = Theme.dark) ~parent series =
  let surface = Surface.create ~focusable:false ~parent 1 in
  let t =
    { surface; ctx = Canvas.get (Surface.layer surface 0); fr = Frame.create (); series; theme;
      paint = Paint.make theme 1.; rect = View.rect () }
  in
  Frame.set_draw t.fr (fun _ _ -> repaint t; false);
  Surface.on_resize surface (fun () -> layout t);
  layout t;
  t

let set_series t s =
  t.series <- s;
  changed t

let set_theme t th =
  t.theme <- th;
  restyle t;
  changed t

let destroy t =
  Frame.cancel t.fr;
  Surface.destroy t.surface
