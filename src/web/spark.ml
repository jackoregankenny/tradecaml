(* A sparkline, and the pattern every widget follows: a Surface for the
   canvas, a Frame client to draw on the page's animation loop, and Paint
   rebuilt when the theme or the pixel ratio changes. *)

open Tradecaml

type t = {
  surface : Surface.t;
  ctx : Canvas.t;
  fr : Frame.t;
  mutable series : Series.t;
  mutable theme : Theme.t;
  mutable paint : Paint.t;
  view : View.t;  (* the whole series *)
  plot : View.rect;  (* inset by the last-value dot's radius *)
  clip : View.rect;  (* the whole canvas *)
  range : Series.range;
  lod : Lod.out;
}

(* The series' extent, with 5% headroom above and below. *)
let fit t =
  let s = t.series in
  Series.minmax s 0 (Series.length s) t.range;
  let lo = t.range.lo and hi = t.range.hi in
  let pad = 0.05 *. if hi -. lo > 1e-12 then hi -. lo else Float.max 1e-9 (Float.abs hi *. 0.02) in
  t.view.x0 <- Series.x s 0;
  t.view.x1 <- Series.last_x s;
  t.view.y0 <- lo -. pad;
  t.view.y1 <- hi +. pad

(* Device px rects for the canvas and, a dot's radius in, the line. *)
let place t =
  let d = Surface.dpr t.surface in
  let w = Float.round (Surface.width t.surface *. d) and h = Float.round (Surface.height t.surface *. d) in
  let r = Float.round (3. *. d) in
  t.clip.width <- w;
  t.clip.height <- h;
  t.plot.left <- r;
  t.plot.top <- r;
  t.plot.width <- Float.max 1. (w -. (2. *. r));
  t.plot.height <- Float.max 1. (h -. (2. *. r))

let last_dot t =
  let c = t.ctx and d = Surface.dpr t.surface and s = t.series in
  Canvas.circle c (View.px t.view t.plot (Series.last_x s)) (View.py t.view t.plot (Series.last_y s)) (2.5 *. d);
  Canvas.fill_style c t.paint.line;
  Canvas.fill c;
  Canvas.line_width c d;
  Canvas.stroke_style c t.paint.bg;
  Canvas.stroke c

(* Lod reduces the series to at most four points per pixel column. *)
let draw t =
  place t;
  Canvas.clear t.ctx t.clip.width t.clip.height;
  if Series.length t.series >= 2 then begin
    fit t;
    Lod.compute t.series t.view t.plot t.lod;
    let width = Float.max 1. (t.theme.line_width *. 0.75 *. Surface.dpr t.surface) in
    Canvas.draw_line t.ctx ~color:t.paint.line ~width ~clip:t.clip (Lod.points t.lod) (Lod.length t.lod);
    last_dot t
  end

let changed t = Frame.request t.fr

let restyle t = t.paint <- Paint.make t.theme (Surface.dpr t.surface)

let layout t =
  if Surface.layout t.surface then restyle t;
  changed t

let create ?(theme = Theme.dark) ~parent series =
  let surface = Surface.create ~focusable:false ~parent 1 in
  let t =
    { surface; ctx = Canvas.get (Surface.layer surface 0); fr = Frame.create (); series; theme;
      paint = Paint.make theme 1.; view = View.create (); plot = View.rect (); clip = View.rect ();
      range = Series.range (); lod = Lod.out () }
  in
  (* One layer, so no dirty bits: a frame is always a full redraw. *)
  Frame.set_draw t.fr (fun _ _ -> draw t; false);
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
