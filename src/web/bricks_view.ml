(* Kagi lines and point & figure columns in Canvas 2D, one brick per bar
   of the brick model. *)

open Tradecaml

let py m v pr p = View.py v pr (Model.to_y m p)
let px v pr i = Float.round (View.px v pr (float_of_int i))

(* A vertical run of a Kagi line, centred on [x]. *)
let run c (p : Paint.t) ~thick ~thin x y0 y1 yang =
  let w = if yang then thick else thin in
  C2d.fill_style c (if yang then p.up else p.down);
  C2d.fill_rect c (x -. Float.floor (w /. 2.)) (Float.min y0 y1) w (Float.abs (y1 -. y0) +. w)

(* The horizontal from one brick's end to the next brick. *)
let join c (p : Paint.t) ~thick ~thin ~x0 ~x1 y yang =
  let w = if yang then thick else thin in
  C2d.fill_style c (if yang then p.up else p.down);
  C2d.fill_rect c x0 (y -. Float.floor (w /. 2.)) (x1 -. x0) w

(* Kagi: each brick a vertical line from its turn to its end, thick in the
   up colour while yang and thin in the down colour while yin, switching
   where it crosses the previous extreme; horizontals join them. *)
let kagi c p ~d m b bk ~i0 ~i1 =
  let v = Model.view m and pr = Model.plot m in
  let thick = Float.max 2. (Float.round (2.5 *. d)) and thin = Float.max 1. (Float.floor d) in
  for i = i0 to i1 - 1 do
    let x = px v pr i and yo = py m v pr (Bars.open_ b i) and yc = py m v pr (Bars.close b i) in
    let yang0 = Bricks.thick bk i and sw = Bricks.switch bk i in
    let yang1 = if Float.is_nan sw then yang0 else not yang0 in
    if Float.is_nan sw then run c p ~thick ~thin x yo yc yang0
    else begin
      run c p ~thick ~thin x yo (py m v pr sw) yang0;
      run c p ~thick ~thin x (py m v pr sw) yc yang1
    end;
    if i + 1 < Bars.length b then join c p ~thick ~thin ~x0:x ~x1:(px v pr (i + 1)) yc yang1
  done

(* One X (rising) or O (falling) of radius [r] at [x, y]. *)
let mark c ~up ~r x y =
  if up then begin
    C2d.move_to c (x -. r) (y -. r);
    C2d.line_to c (x +. r) (y +. r);
    C2d.move_to c (x +. r) (y -. r);
    C2d.line_to c (x -. r) (y +. r)
  end
  else begin
    C2d.move_to c (x +. r) y;
    ignore (Jsx.meth c "arc" [| Jsx.num x; Jsx.num y; Jsx.num r; Jsx.num 0.; Jsx.num 6.2832 |])
  end

(* A column's boxes, or a solid bar when they are too small to draw. *)
let column c (p : Paint.t) ~d ~box ~r m v pr b i =
  let x = px v pr i and o = Bars.open_ b i and cl = Bars.close b i in
  let up = cl > o in
  if r < 2.5 *. d then begin
    C2d.fill_style c (if up then p.up else p.down);
    let y0 = py m v pr (Float.max o cl +. (box /. 2.)) and y1 = py m v pr (Float.min o cl -. (box /. 2.)) in
    C2d.fill_rect c (x -. r) y0 (Float.max 1. (2. *. r)) (y1 -. y0)
  end
  else begin
    C2d.stroke_style c (if up then p.up else p.down);
    C2d.begin_path c;
    for j = 0 to int_of_float (Float.round (Float.abs (cl -. o) /. box)) do
      mark c ~up ~r x (Float.round (py m v pr (Float.min o cl +. (float_of_int j *. box))))
    done;
    C2d.stroke c
  end

let point_figure c p ~d m b bk ~i0 ~i1 =
  let v = Model.view m and pr = Model.plot m and box = Bricks.box bk in
  let box_px = Float.abs (py m v pr 0. -. py m v pr box) and sx = pr.width /. (v.x1 -. v.x0) in
  let r = Float.floor (Float.min (sx *. 0.4) (box_px *. 0.42)) in
  C2d.line_width c (Float.max 1. (Float.round (1.5 *. d)));
  for i = i0 to i1 - 1 do column c p ~d ~box ~r m v pr b i done

(* One brick past each edge, so lines into the view are drawn. *)
let draw c p ~dpr:d m b bk ~kagi:k ~i0 ~i1 =
  let i0 = Int.max 0 (i0 - 1) and i1 = Int.min (Bars.length b) (i1 + 1) in
  C2d.clipped c (Model.plot m) (fun () ->
      if k then kagi c p ~d m b bk ~i0 ~i1 else point_figure c p ~d m b bk ~i0 ~i1)
