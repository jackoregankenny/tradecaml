(* Footprint bars in Canvas 2D: per bar a thin candle, then one cell per
   price row with bid volume left of the middle and ask volume right. *)

open Tradecaml

(* What every bar of a frame shares. *)
type layout = {
  m : Model.t;
  v : View.t;
  pr : View.rect;
  d : float;  (* dpr *)
  half : float;  (* half a bar's width *)
  cw : float;  (* the candle's width *)
  gap : float;  (* between cells, and the wick's width *)
  step : float;  (* price per row *)
  text_on : bool;  (* cells wide enough for numbers *)
}

let py l p = View.py l.v l.pr (Model.to_y l.m p)

(* Rows merge 1, 2, 5, 10... ticks to stay at least 15 px tall, and to
   keep the tallest bar under 65,536 of them. *)
let merge_for ~tick_px ~span ~d =
  let merge = ref 1 and e = ref 0 in
  while (float_of_int !merge *. tick_px < 15. *. d || span / !merge >= 65_536) && !merge < 100_000_000 do
    incr e;
    merge := [| 1; 2; 5 |].(!e mod 3) * int_of_float (10. ** float_of_int (!e / 3))
  done;
  !merge

let layout m b fp ~i0 ~i1 ~dpr:d =
  let span = ref 0 in
  for i = i0 to i1 - 1 do span := Int.max !span (Footprint.span fp b i) done;
  let v = Model.view m and pr = Model.plot m in
  let sx = pr.width /. (v.x1 -. v.x0) and tick = Footprint.tick fp in
  let py p = View.py v pr (Model.to_y m p) in
  let merge = merge_for ~tick_px:(Float.abs (py (Bars.last_close b) -. py (Bars.last_close b +. tick))) ~span:!span ~d in
  let half = Float.round (sx *. 0.45) and cw = Float.max (2. *. d) (Float.round (sx *. 0.06)) in
  ( { m; v; pr; d; half; cw; gap = Float.max 1. (Float.floor d); step = float_of_int merge *. tick;
      text_on = (2. *. half) -. cw >= 64. *. d },
    merge )

(* Row [k]'s top and bottom, from the footprint's first row [r0]. *)
let row_top l r0 k = Float.round (py l (float_of_int (r0 + k + 1) *. l.step))
let row_bottom l r0 k = Float.round (py l (float_of_int (r0 + k) *. l.step))

(* The rows on screen, [a..z]. Computed as floats: a price far off the
   scale has no int row. *)
let visible_rows l fp =
  let row y = Float.floor (Model.of_y l.m y /. l.step) -. float_of_int (Footprint.row0 fp) in
  let last = float_of_int (Footprint.rows fp - 1) in
  (int_of_float (Float.min (last +. 1.) (Float.max 0. (row l.v.y0))),
   int_of_float (Float.max (-1.) (Float.min last (row l.v.y1))))

let candle c (p : Paint.t) l b i ~x0 =
  let o = Bars.open_ b i and cl = Bars.close b i in
  Canvas.fill_style c (if cl >= o then p.up else p.down);
  let yh = py l (Bars.high b i) and yl = py l (Bars.low b i) in
  Canvas.fill_rect c (Float.round (x0 +. (l.cw /. 2.) -. (l.gap /. 2.))) yh l.gap (yl -. yh);
  let yo = py l (Float.max o cl) in
  Canvas.fill_rect c x0 yo l.cw (Float.max l.gap (py l (Float.min o cl) -. yo))

(* The busiest row (the bar's point of control), the largest |ask - bid|,
   and the bar's delta. *)
let poc fp =
  let best = ref 0 in
  for k = 0 to Footprint.rows fp - 1 do
    if Footprint.bid fp k +. Footprint.ask fp k > Footprint.bid fp !best +. Footprint.ask fp !best then best := k
  done;
  !best

let max_delta fp =
  let m = ref 0. in
  for k = 0 to Footprint.rows fp - 1 do m := Float.max !m (Float.abs (Footprint.ask fp k -. Footprint.bid fp k)) done;
  !m

let delta fp =
  let s = ref 0. in
  for k = 0 to Footprint.rows fp - 1 do s := !s +. Footprint.ask fp k -. Footprint.bid fp k done;
  !s

let outline c (p : Paint.t) l ~left ~x1 ~yt ~yb =
  let g = l.gap in
  Canvas.stroke_style c p.text_strong;
  Canvas.begin_path c;
  Canvas.rect c (left +. (g /. 2.)) (yt +. (g *. 1.5)) (x1 -. left -. g) (yb -. yt -. (2. *. g));
  Canvas.stroke c

(* Cells tinted by delta, faint to strong; the POC outlined. *)
let cells c (p : Paint.t) ~up ~down l fp ~left ~x1 =
  let r0 = Footprint.row0 fp and dmax = max_delta fp and poc = poc fp and g = l.gap in
  let a, z = visible_rows l fp in
  for k = a to z do
    let bd = Footprint.bid fp k and ak = Footprint.ask fp k in
    if bd +. ak > 0. then begin
      let yt = row_top l r0 k and yb = row_bottom l r0 k in
      let lvl = if dmax > 0. then Int.min 7 (int_of_float (8. *. Float.abs (ak -. bd) /. dmax)) else 0 in
      Canvas.fill_style c (if ak >= bd then up.(lvl) else down.(lvl));
      Canvas.fill_rect c left (yt +. g) (x1 -. left) (yb -. yt -. g);
      if k = poc then outline c p l ~left ~x1 ~yt ~yb
    end
  done

(* Diagonal imbalances: bid at least 3x the ask a row below, or ask 3x the
   bid a row above. *)
let bid_heavy fp k = k + 1 < Footprint.rows fp && Footprint.bid fp k >= 3. *. Float.max 1. (Footprint.ask fp (k + 1))
let ask_heavy fp k = k > 0 && Footprint.ask fp k >= 3. *. Float.max 1. (Footprint.bid fp (k - 1))

(* Volumes either side of [mid]: plain rows, or with [bold] the imbalances
   in the side's colour. *)
let volumes c (p : Paint.t) l fp ~mid ~bold =
  let r0 = Footprint.row0 fp and d = l.d in
  Canvas.font c p.fonts.(if bold then Paint.f_axis_bold else Paint.f_axis);
  let a, z = visible_rows l fp in
  for k = a to z do
    let y = (row_top l r0 k +. row_bottom l r0 k) /. 2. in
    if bid_heavy fp k = bold then begin
      Canvas.fill_style c (if bold then p.down else p.text_strong);
      Canvas.text_align c p.right;
      Canvas.fill_text c (Text.compact (Footprint.bid fp k)) (mid -. (5. *. d)) y
    end;
    if ask_heavy fp k = bold then begin
      Canvas.fill_style c (if bold then p.up else p.text_strong);
      Canvas.text_align c p.left;
      Canvas.fill_text c (Text.compact (Footprint.ask fp k)) (mid +. (5. *. d)) y
    end
  done

let bar_delta c (p : Paint.t) l fp ~mid =
  let dl = delta fp in
  Canvas.text_align c p.center;
  Canvas.fill_style c (if dl >= 0. then p.up else p.down);
  Canvas.fill_text c ((if dl > 0. then "+" else "") ^ Text.compact dl) mid
    (row_bottom l (Footprint.row0 fp) 0 +. (11. *. l.d))

let bar c p ~up ~down l b fp i ~merge =
  Footprint.fill fp b i ~merge;
  let x = View.px l.v l.pr (float_of_int i) in
  let x0 = x -. l.half and x1 = x +. l.half in
  candle c p l b i ~x0;
  let left = x0 +. l.cw +. Float.round (3. *. l.d) in
  cells c p ~up ~down l fp ~left ~x1;
  if l.text_on then begin
    let mid = Float.round ((left +. x1) /. 2.) in
    volumes c p l fp ~mid ~bold:false;
    volumes c p l fp ~mid ~bold:true;
    bar_delta c p l fp ~mid
  end

let draw c (p : Paint.t) ~up ~down ~dpr m b fp ~i0 ~i1 =
  let l, merge = layout m b fp ~i0 ~i1 ~dpr in
  Canvas.clipped c l.pr (fun () ->
      Canvas.text_baseline c p.middle;
      Canvas.line_width c l.gap;
      let ordinary = { l with cw = Float.round (l.half *. 1.6) } in
      for i = i0 to i1 - 1 do
        if Footprint.span fp b i > 0 then bar c p ~up ~down l b fp i ~merge
        else candle c p ordinary b i ~x0:(View.px l.v l.pr (float_of_int i) -. ordinary.cw /. 2.)
      done)
