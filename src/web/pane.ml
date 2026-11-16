open Tradecaml

type t = {
  rect : View.rect;
  yv : View.t;
  mutable weight : float;
  mutable ticks : Ticks.numeric;
  mutable labels : string array;
}

let create ?(rect = View.rect ()) ?(yv = View.create ()) weight =
  { rect; yv; weight; ticks = { Ticks.step = nan; decimals = 0; values = [||] }; labels = [||] }

let follow p (v : View.t) =
  p.yv.x0 <- v.x0;
  p.yv.x1 <- v.x1

let retick p ~lo ~hi ~height_css =
  let yt = Ticks.numeric ~lo ~hi ~count:(Int.max 2 (int_of_float (height_css /. 30.))) in
  let old = p.ticks in
  if not
       (yt.step = old.step && yt.decimals = old.decimals
       && Array.length yt.values = Array.length old.values
       && (Array.length yt.values = 0 || yt.values.(0) = old.values.(0)))
  then begin
    p.ticks <- yt;
    p.labels <- Array.map (fun v -> Ticks.format_number ~decimals:yt.decimals v) yt.values
  end

let set_y p ~lo ~hi ~dpr =
  p.yv.y0 <- lo;
  p.yv.y1 <- hi;
  retick p ~lo:p.yv.y0 ~hi:p.yv.y1 ~height_css:(p.rect.height /. dpr)

let fit p ~lo ~hi ~dpr =
  let lo, hi = if lo <= hi then (lo, hi) else (-1., 1.) in
  let span = if hi -. lo > 1e-12 then hi -. lo else Float.max 1e-9 (Float.abs hi *. 0.02) in
  set_y p ~lo:(lo -. (span *. 0.1)) ~hi:(hi +. (span *. 0.1)) ~dpr

let label_decimals p = Int.max 2 (p.ticks.decimals + 1)

let stack ps ~total =
  let count = List.length ps in
  let avail = total -. float_of_int (count - 1) in
  let wsum = List.fold_left (fun a p -> a +. p.weight) 0. ps in
  let top = ref 0. in
  List.iteri
    (fun i p ->
      let h = if i = count - 1 then total -. !top else Float.round (avail *. p.weight /. wsum) in
      p.rect.left <- 0.;
      p.rect.top <- !top;
      p.rect.height <- Float.max 0. h;
      top := !top +. h +. 1.)
    ps

let bottom ps = List.fold_left (fun a p -> Float.max a (p.rect.top +. p.rect.height)) 0. ps

let separator_at ps ~y ~dpr =
  let sep = ref (-1) in
  for k = 0 to Array.length ps - 2 do
    let r = ps.(k).rect in
    if Float.abs (y -. ((r.top +. r.height +. 0.5) /. dpr)) <= 3. then sep := k
  done;
  !sep

let resize ps ~above dy ~min_h =
  if above + 1 < Array.length ps then begin
    let a = ps.(above) and b = ps.(above + 1) in
    let dy = Float.max (min_h -. a.rect.height) (Float.min (b.rect.height -. min_h) dy) in
    let h = a.rect.height +. b.rect.height in
    if h > 0. then begin
      let dw = dy /. h *. (a.weight +. b.weight) in
      a.weight <- a.weight +. dw;
      b.weight <- b.weight -. dw
    end
  end

let contains p y =
  let r = p.rect in
  y >= r.top && y <= r.top +. r.height && r.height > 0.

let draw_grid c (s : Paint.t) ~dpr:d ~right:pw (yv : View.t) (r : View.rect) values labels =
  let inside y = y >= r.top && y <= r.top +. r.height in
  C2d.line_width c 1.;
  C2d.stroke_style c s.s_grid;
  C2d.begin_path c;
  Array.iter (fun y -> let y = View.py yv r y in if inside y then C2d.hline c 0. pw y) values;
  C2d.stroke c;
  C2d.font c s.fonts.(Paint.f_axis);
  C2d.fill_style c s.s_text;
  C2d.text_align c s.left;
  C2d.text_baseline c s.middle;
  Array.iteri
    (fun i y ->
      let y = View.py yv r y in
      if y >= r.top +. (6. *. d) && y <= r.top +. r.height -. (6. *. d) then
        C2d.fill_text c labels.(i) (pw +. (10. *. d)) (Float.round y))
    values
