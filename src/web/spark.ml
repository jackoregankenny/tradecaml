(* A sparkline: one Canvas 2D layer on a Surface, drawn through Frame. The
   series is reduced by Lod to the canvas width each frame it changes. *)

open Tradecaml

type t = {
  surface : Surface.t;
  ctx : C2d.t;
  fr : Frame.t;
  mutable series : Series.t;
  mutable theme : Theme.t;
  mutable line : Jsx.t;  (* colour strings, rebuilt per theme *)
  mutable dot_ring : Jsx.t;
  view : View.t;
  plot : View.rect;  (* where the line goes, inset by a dot's radius *)
  clip : View.rect;  (* the whole canvas *)
  range : Series.range;
  lod : Lod.out;
}

let restyle t =
  t.line <- Jsx.str (Theme.css t.theme.line);
  t.dot_ring <- Jsx.str (Theme.css t.theme.background)

let draw t =
  let s = t.surface and c = t.ctx in
  let d = s.dpr in
  C2d.clear c (s.css_w *. d) (s.css_h *. d);
  let sr = t.series in
  let n = Series.length sr in
  if n >= 2 then begin
    (* The whole series, a dot's radius in from every edge. *)
    let pad = Float.round (3. *. d) in
    t.plot.left <- pad;
    t.plot.top <- pad;
    t.plot.width <- Float.max 1. (Float.round (s.css_w *. d) -. (2. *. pad));
    t.plot.height <- Float.max 1. (Float.round (s.css_h *. d) -. (2. *. pad));
    Series.minmax sr 0 n t.range;
    let lo = t.range.lo and hi = t.range.hi in
    let span = if hi -. lo > 1e-12 then hi -. lo else Float.max 1e-9 (Float.abs hi *. 0.02) in
    t.view.x0 <- Series.x sr 0;
    t.view.x1 <- Series.last_x sr;
    t.view.y0 <- lo -. (span *. 0.05);
    t.view.y1 <- hi +. (span *. 0.05);
    Lod.compute sr t.view t.plot t.lod;
    let width = Float.max 1. (t.theme.line_width *. 0.75 *. d) in
    t.clip.width <- s.css_w *. d;
    t.clip.height <- s.css_h *. d;
    C2d.draw_line c ~color:t.line ~width ~clip:t.clip (Lod.points t.lod) (Lod.length t.lod);
    let x = View.px t.view t.plot (Series.last_x sr) and y = View.py t.view t.plot (Series.last_y sr) in
    C2d.circle c x y (2.5 *. d);
    C2d.fill_style c t.line;
    C2d.fill c;
    C2d.line_width c d;
    C2d.stroke_style c t.dot_ring;
    C2d.stroke c
  end

let changed t = Frame.invalidate t.fr 1

let create ?(theme = Theme.dark) ~parent series =
  let surface = Surface.create ~focusable:false ~parent 1 in
  let t =
    { surface; ctx = C2d.get (Surface.layer surface 0); fr = Frame.create (); series; theme;
      line = Jsx.null; dot_ring = Jsx.null; view = View.create (); plot = View.rect (); clip = View.rect ();
      range = Series.range (); lod = Lod.out () }
  in
  restyle t;
  Frame.set_draw t.fr (fun _ ->
      if Frame.is_dirty t.fr 1 then draw t;
      Frame.clear t.fr;
      false);
  ignore (Surface.layout surface);
  Surface.on_resize surface (fun () ->
      ignore (Surface.layout surface);
      changed t);
  changed t;
  t

let set_series t s =
  t.series <- s;
  changed t

let set_theme t th =
  t.theme <- th;
  restyle t;
  changed t

let destroy t =
  Frame.clear t.fr;
  Surface.destroy t.surface
