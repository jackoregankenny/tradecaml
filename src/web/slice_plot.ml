open Tradecaml
module C = Canvas
module Charts = Slice.Charts

type measure = Average | Total

(* The same edges in device pixels drive picking, dragging and painting.
   Keep the left margin fixed even when the numbers change mid-drag. *)
type t = {
  surface : Surface.t;
  ctx : C.t;
  cache : C.measure;
  mutable paint : Paint.t;
  charts : Charts.t;
  chart : int;
  axis : Slice.Axis.t;
  marks : (float * string) array;  (* under the chart: how many bars along, and what it says *)
  format : float -> string;
  noun : string;
  mutable up : float;  (* how far the bars and their errors reach above zero *)
  mutable down : float;  (* and below it *)
}

(* Names go under the middle of their bars. Numbers mark the edges. *)
let marks axis =
  let n = Slice.Axis.bins axis in
  let edges = Array.init (n + 1) (fun i -> Float.of_int i, Slice.Axis.edge axis i) in
  if Array.exists (fun (_, s) -> String.length s > 0) edges then edges
  else Array.init n (fun i -> Float.of_int i +. 0.5, Slice.Axis.label axis i)

let create surface theme charts chart axis format noun =
  { surface; ctx = C.get (Surface.layer surface 0); cache = C.measure_cache ();
    paint = Paint.make theme (Surface.dpr surface); charts; chart; format; noun;
    axis; marks = marks axis; up = 0.; down = 0. }

let dpr t = Surface.dpr t.surface
let width t = Surface.px_width t.surface
let height t = Surface.px_height t.surface
let bins t = Slice.Axis.bins t.axis
let left t = Float.min (49. *. dpr t) (width t *. 0.23)
let step t = Float.max 1. (width t -. left t -. 10. *. dpr t) /. float (bins t)
let edge t i = left t +. float i *. step t
let centre t i = edge t i +. step t *. 0.5
let top t = 40. *. dpr t
let foot t = height t -. 26. *. dpr t
let strip t = Float.min (26. *. dpr t) (0.18 *. (foot t -. top t))
let bottom t = foot t -. strip t -. 8. *. dpr t

(* Device pixels for one unit of the outcome. *)
let unit_ t = if t.up +. t.down > 0. then (bottom t -. top t) /. (t.up +. t.down) else 0.
let zero t = if unit_ t > 0. then top t +. (t.up *. unit_ t) else (top t +. bottom t) *. 0.5
let bar t i = Charts.bar t.charts ~chart:t.chart i
let whole t i = Charts.whole t.charts ~chart:t.chart i

let restyle t theme =
  t.paint <- Paint.make theme (dpr t);
  C.clear_measures t.cache

let range t first last =
  if first < 0 then "" else Slice.Axis.span t.axis ~first ~last

let describe t i =
  let (#{ rows; mean; error; total } : Charts.group) = bar t i in
  let name = Slice.Axis.label t.axis i ^ " · " ^ Text.group (string_of_int rows) ^ " " ^ t.noun in
  if rows = 0 then [ name; "Nothing here" ]
  else
    let fmt x = t.format (Float_u.to_float x) in
    let error = if rows < 2 then "" else " ± " ^ fmt error in
    [ name; "Average " ^ fmt mean ^ error; "Total " ^ fmt total ]

let values measure (g : Charts.group) =
  let error = if g.#rows < 2 then 0. else Float_u.to_float g.#error in
  match measure with
  | Average -> Float_u.to_float g.#mean, error
  | Total -> Float_u.to_float g.#total, error *. float g.#rows

let fit t measure dragging =
  let up = ref 0. and down = ref 0. and count = ref 1 in
  for i = 0 to bins t - 1 do
    count := Int.max !count (whole t i).#rows;
    let group = bar t i in
    if group.#rows > 0 then begin
      let value, error = values measure group in
      up := Float.max !up (value +. error);
      down := Float.max !down (error -. value)
    end
  done;
  (* Room for the smaller side's label, and for a glimpse of the other colour. *)
  let least = 0.12 *. Float.max !up !down in
  let fit old now = if dragging then Float.max old now else Float.max now least in
  t.up <- fit t.up !up;
  t.down <- fit t.down !down;
  !count

let axes t =
  let c = t.ctx and p = t.paint and d = dpr t in
  C.text_baseline c p.middle;
  C.text_align c p.right;
  C.font c p.fonts.(Paint.f_axis);
  C.fill_style c p.text;
  let measure = C.measure t.cache c ~font:Paint.f_axis in
  let line y colour label =
    C.stroke_style c colour;
    C.begin_path c; C.hline c (left t) (edge t (bins t)) y; C.stroke c;
    let x = left t -. 7. *. d in
    if measure label <= x then C.fill_text c label x y
  in
  line (zero t) p.crosshair "0";
  let limit y value = if Float.abs (y -. zero t) > 15. *. d then line y p.grid (t.format value) in
  if unit_ t > 0. then begin
    limit (top t) t.up;
    limit (bottom t) (-.t.down)
  end;
  C.text_align c p.left;
  (* Every mark if they fit, or every second, every third... *)
  let n = Array.length t.marks in
  let place (along, s) =
    let w = measure s and middle = left t +. (along *. step t) in
    Float.max (left t) (Float.min (width t -. w -. 3. *. d) (middle -. 0.5 *. w))
  in
  let rec fits stride i from =
    i >= n
    || (let x = place t.marks.(i) and w = measure (snd t.marks.(i)) in
        (w = 0. || x >= from) && fits stride (i + stride) (if w = 0. then from else x +. w +. 8. *. d))
  in
  let first = if n > 1 && String.length (snd t.marks.(0)) = 0 then 1 else 0 in
  let rec stride k = if k >= n || fits k first 0. then k else stride (k + 1) in
  let rec write k i =
    if i < n then begin
      C.fill_text c (snd t.marks.(i)) (place t.marks.(i)) (height t -. 12. *. d);
      write k (i + k)
    end
  in
  write (stride 1) first

let column t measure count i ~dim ~filtered =
  let c = t.ctx and p = t.paint and group = bar t i in
  let alpha = if dim then 0.28 else 1. in
  let gap = Float.min (2. *. dpr t) (step t *. 0.12) in
  let x = edge t i +. gap and w = step t -. 2. *. gap in
  let h n = float n /. float count *. strip t in
  if filtered then begin
    let height = h (whole t i).#rows in
    if height > 0. then begin
      C.global_alpha c (0.4 *. alpha);
      C.stroke_style c p.text;
      C.begin_path c; C.rect c x (foot t -. height) w height; C.stroke c
    end
  end;
  if group.#rows > 0 then begin
    let height = h group.#rows in
    C.global_alpha c (0.65 *. alpha);
    C.fill_style c p.text;
    C.fill_rect c x (foot t -. height) w height;
    let value, error = values measure group in
    let y v = zero t -. (v *. unit_ t) in
    let pale = group.#rows < 2 || Float.abs value <= 2. *. error in
    C.global_alpha c (alpha *. if pale then 0.34 else 0.94);
    C.fill_style c (if value > 0. then p.up else p.down);
    C.fill_rect c x (zero t) w (y value -. zero t);
    if error > 0. then begin
      let mid = centre t i and cap = Float.min (w *. 0.25) (3. *. dpr t) in
      let a = y (value +. error) and b = y (value -. error) in
      C.global_alpha c (0.85 *. alpha);
      C.stroke_style c p.text_strong;
      C.begin_path c;
      C.vline c mid a b;
      C.hline c (mid -. cap) (mid +. cap) a;
      C.hline c (mid -. cap) (mid +. cap) b;
      C.stroke c
    end
  end;
  C.global_alpha c 1.

let band t first last =
  let c = t.ctx and d = dpr t in
  let x = edge t first and right = edge t (last + 1) in
  let y = top t -. 5. *. d and h = foot t -. top t +. 8. *. d in
  C.fill_style c t.paint.line;
  C.global_alpha c 0.13;
  C.fill_rect c x y (right -. x) h;
  C.global_alpha c 1.;
  let handle at =
    C.fill_rect c (at -. d) y (2. *. d) h;
    let middle = (top t +. bottom t) *. 0.5 in
    C.round_rect c (at -. 2.5 *. d) (middle -. 9. *. d) (5. *. d) (18. *. d) (2. *. d)
  in
  handle x; handle right

let readout t i =
  let c = t.ctx and p = t.paint and d = dpr t in
  C.font c p.fonts.(Paint.f_axis_bold);
  let measure = C.measure t.cache c ~font:Paint.f_axis_bold in
  let room = width t -. 18. *. d in
  let lines = match describe t i with
    | [ name; average; total ] when measure (average ^ " · " ^ total) <= room -> [ name; average ^ " · " ^ total ]
    | lines -> lines
  in
  let w = Float.min room (List.fold_left (fun w s -> Float.max w (measure s)) 0. lines) +. 18. *. d in
  let x = if centre t i > width t *. 0.5 then 0. else width t -. w in
  let y = top t -. 6. *. d in
  C.fill_style c p.label_bg;
  C.round_rect c x y w ((10. +. 17. *. float (List.length lines)) *. d) (4. *. d);
  C.fill_style c p.label_text;
  List.iteri (fun k s -> C.fill_text c s (x +. 9. *. d) (y +. (13. +. 17. *. float k) *. d)) lines

let draw t measure ~dragging ~filtered ~cursor ~first ~last =
  let c = t.ctx in
  C.fill_style c t.paint.bg;
  C.fill_rect c 0. 0. (width t) (height t);
  if bottom t > top t then begin
    C.line_width c 1.;
    let count = fit t measure dragging in
    axes t;
    if cursor >= 0 then begin
      C.fill_style c t.paint.text;
      C.global_alpha c 0.12;
      C.fill_rect c (edge t cursor) (top t) (step t) (foot t -. top t);
      C.global_alpha c 1.
    end;
    for i = 0 to bins t - 1 do
      column t measure count i ~dim:(first >= 0 && (i < first || i > last)) ~filtered
    done;
    if first >= 0 then band t first last;
    if cursor >= 0 && not dragging then readout t cursor
  end
