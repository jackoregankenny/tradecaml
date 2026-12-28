open Tradecaml
module Curve = Profit.Curve
module C = Canvas

(* All row intervals include both ends. The visible rows [lo, hi] set
   the scale. Only the measured rows [first, last] contribute to the high,
   even when the start of the selection has scrolled out of sight. *)
type bar = { strip : Jsx.t; amount : Jsx.t }

type t = {
  surface : Surface.t;
  ctx : C.t;
  overlay : C.t;
  cache : C.measure;
  curve : Curve.t;
  format : float -> string;
  header : Jsx.t;
  title : Jsx.t;
  facts : Jsx.t array;
  footer : Jsx.t;
  bars : bar array;
  status : Jsx.t;
  mutable said : string;
  mutable selection : string;
  mutable paint : Paint.t;
  mutable weight : float;
  mutable lo : int;
  mutable hi : int;
  mutable low : float;
  mutable high : float;
  mutable highs : float array;
  mutable points : Float.Array.t;
}

let styles el = List.iter (fun (k,v) -> Jsx.style el k v)
let attr el k s = ignore (Jsx.meth el "setAttribute" [| Jsx.str k; Jsx.str s |])
let content el s = Jsx.set el "textContent" (Jsx.str s)
let px n = Text.fixed 1 n ^ "px"
let append parent tag =
  let el = Jsx.el tag in
  Jsx.append_child parent el; el

let truncate el =
  styles el ["whiteSpace", "nowrap"; "textOverflow", "ellipsis"; "overflow", "hidden"]

let make_bar footer name =
  let row = append footer "div" in
  styles row ["display", "grid"; "gridTemplateColumns", "min(35%, 150px) 1fr min(25%, 120px)";
              "alignItems", "center"; "gap", "8px"; "height", "28px"];
  let label = append row "span" in
  content label name; truncate label; attr label "title" name;
  let track = append row "div" in
  styles track ["position", "relative"; "height", "100%"];
  let zero = append track "div" in
  styles zero ["position", "absolute"; "left", "50%"; "width", "1px"; "height", "100%";
               "background", "currentColor"; "opacity", "0.3"];
  let strip = append track "div" in
  styles strip ["position", "absolute"; "height", "10px"; "top", "9px"; "borderRadius", "2px"];
  let amount = append row "strong" in
  truncate amount;
  styles amount ["textAlign", "right"; "fontWeight", "600"];
  { strip; amount }

let create surface theme curve format names =
  let root = Surface.root surface in
  styles root ["fontVariantNumeric", "tabular-nums"; "fontSize", "13px"; "outlineOffset", "-2px"];
  let header = append root "div" in
  attr header "role" "group";
  styles header ["position", "absolute"; "top", "0"; "left", "0"; "right", "0"; "display", "grid";
                 "alignItems", "center"; "fontSize", "12px"; "pointerEvents", "none"];
  let labels = [| "Profit"; "Worst fall"; "Back in"; "Longest below a high" |] in
  let boxes = Array.map (fun _ -> append header "div") labels in
  let titles = Array.map (fun box -> append box "span") boxes in
  let facts = Array.mapi (fun i box ->
      Jsx.style box "minWidth" "0";
      content titles.(i) labels.(i);
      let value = append box "strong" in
      truncate value;
      styles value ["display", "block"; "fontWeight", "600"; "lineHeight", "1.35"];
      value) boxes in
  let footer = append root "div" in
  styles footer ["position", "absolute"; "bottom", "0"; "left", "0"; "right", "0"; "boxSizing", "border-box";
                 "overflowY", "auto"; "touchAction", "pan-y"];
  let bars = Array.map (make_bar footer) names in
  let status = append root "div" in
  attr status "role" "status";
  styles status ["position", "absolute"; "width", "1px"; "height", "1px"; "overflow", "hidden"; "clipPath", "inset(50%)"];
  { surface; ctx = C.get (Surface.layer surface 0); overlay = C.get (Surface.layer surface 1);
    cache = C.measure_cache (); curve; format; header; title = titles.(0); facts; footer; bars; status; said = ""; selection = "";
    paint = Paint.make theme 1.; weight = theme.line_width; lo = 0; hi = Curve.length curve - 1;
    low = 0.; high = 0.; highs = [||]; points = Float.Array.create 0 }

let dpr t = Surface.dpr t.surface
let width t = Surface.px_width t.surface
let height t = Surface.px_height t.surface
let narrow t = Surface.width t.surface < 640.
let margin t = if narrow t then 12. else 20.
let head t = if narrow t then 108. else 78.
let foot t =
  if Array.length t.bars = 0 then 0.
  else Float.min (24. +. 28. *. float (Array.length t.bars)) (Surface.height t.surface *. 0.36)
let left t = Float.round (margin t *. dpr t)
let span t = Float.max 1. (Float.round (width t -. left t -. (if narrow t then 63. else 88.) *. dpr t))
let right t = left t +. span t
let top t = (head t +. 14.) *. dpr t
let bottom t = height t -. (foot t +. 35.) *. dpr t
let rows t = t.hi - t.lo + 1
let time t i = Float_u.to_float (Curve.time t.curve i)
let value t i = Float_u.to_float (Curve.total t.curve i)
let x t i =
  let fraction = if t.hi = t.lo then 0.5 else float (i - t.lo) /. float (t.hi - t.lo) in
  left t +. fraction *. (span t -. 1.) +. 0.5
let y t v = bottom t -. (v -. t.low) /. (t.high -. t.low) *. (bottom t -. top t)

let restyle t (theme : Theme.t) =
  t.paint <- Paint.make theme (dpr t);
  t.weight <- theme.line_width;
  C.clear_measures t.cache;
  let compact = narrow t and border = "1px solid " ^ Theme.css theme.border in
  let padding = "0 " ^ px (margin t) in
  styles (Surface.root t.surface) ["fontFamily", theme.font; "color", Theme.css theme.text_strong];
  styles t.header ["gridTemplateColumns", (if compact then "1fr 1fr" else "repeat(4, 1fr)");
                   "height", px (head t); "padding", padding; "borderBottom", border; "color", Theme.css theme.text];
  Array.iter (fun el ->
      styles el ["fontSize", (if compact then "17px" else "23px"); "color", Theme.css theme.text_strong]) t.facts;
  styles t.footer ["fontSize", (if compact then "12px" else "13px"); "height", px (foot t);
                   "padding", "11px " ^ px (margin t); "borderTop", border]

let signed t v = (if v > 0. then "+" else "") ^ t.format v

let duration seconds =
  let pair unit size next suffix =
    let a = Float.floor (seconds /. size) and b = Float.floor (Float.rem seconds size /. (size /. next)) in
    Text.fixed 0 a ^ unit ^ (if b = 0. then "" else " " ^ Text.fixed 0 b ^ suffix)
  in
  if seconds >= 172800. then pair "d" 86400. 24. "h"
  else if seconds >= 3600. then pair "h" 3600. 60. "m"
  else if seconds >= 60. then pair "m" 60. 60. "s"
  else if seconds > 0. && seconds < 1. then Text.fixed 0 (seconds *. 1000.) ^ " ms"
  else Text.fixed 0 seconds ^ "s"

let calendar time = Float.abs time <= 86400e9
let timestamp time =
  if not (calendar time) then Text.number ~decimals:0 time ^ "s"
  else
    let ms = Float.round (time *. 1000.) in
    let second = Float.floor (ms /. 1000.) in
    let part = int_of_float (ms -. second *. 1000.) in
    Ticks.format_time ~with_time:true second ^ ":" ^ Text.pad2 ((int_of_float (Float.rem second 60.) + 60) mod 60)
    ^ (if part = 0 then "" else "." ^ Text.zero_pad 3 part)

(* Every string comes first. If [format] raises, the old figures stay whole. *)
let summary t (theme : Theme.t) ~first ~last ~selected (fall : Curve.fall) =
  let elapsed a b = duration (time t b -. time t a) in
  let spell = Curve.longest_below t.curve ~first ~last in
  let made = value t last -. value t first and drop = Float_u.to_float fall.#drop in
  let back = if drop = 0. then "—" else if fall.#back < 0 then "Not back yet" else elapsed fall.#peak fall.#back in
  let part part i = Float_u.to_float (Curve.part t.curve ~part i) in
  let deltas = Array.mapi (fun k _ -> part k last -. part k first) t.bars in
  let facts = [| signed t made; t.format (-.drop); back; elapsed spell.#from spell.#until |] in
  let amounts = Array.map (signed t) deltas in
  let write el s = content el s; attr el "title" s in
  Array.iter2 write t.facts facts;
  content t.title (if selected then "Selected profit" else "Profit in view");
  attr t.header "aria-label" (if selected then "Selection" else "In view");
  t.selection <-
    (if selected then
       String.concat "" ["Selected "; timestamp (time t first); " to "; timestamp (time t last);
                         ". Profit "; facts.(0); ". Worst fall "; facts.(1)]
     else "Nothing selected");
  let colour v = Theme.css (if v > 0. then theme.up else if v < 0. then theme.down else theme.text_strong) in
  Jsx.style t.facts.(0) "color" (colour made);
  let limit = Array.fold_left (fun m v -> Float.max m (Float.abs v)) 0. deltas in
  Array.iteri (fun k bar ->
      let v = deltas.(k) in
      let length = if limit > 0. then v /. limit *. 50. else 0. in
      let percent x = Text.fixed 3 x ^ "%" in
      styles bar.strip ["width", percent (Float.abs length); "left", percent (50. +. Float.min 0. length);
                        "background", colour v];
      write bar.amount amounts.(k)) t.bars

let axes t =
  let c = t.ctx and p = t.paint and d = dpr t in
  C.text_baseline c p.middle;
  C.text_align c p.right;
  C.font c p.fonts.(Paint.f_axis);
  C.fill_style c p.text;
  C.line_width c 1.;
  let measure = C.measure t.cache c ~font:Paint.f_axis in
  let count = int_of_float ((bottom t -. top t) /. (45. *. d)) in
  let previous = ref "" and zero = t.format 0. in
  Array.iter (fun v ->
      let label = t.format v in
      if label <> !previous && (label <> zero || v = 0. || t.low > 0. || t.high < 0.) then begin
        previous := label;
        C.stroke_style c (if v = 0. then p.crosshair else p.grid_strong);
        C.begin_path c; C.hline c (left t) (right t) (y t v); C.stroke c;
        if measure label <= width t -. right t -. 11. *. d then
          C.fill_text c label (width t -. 8. *. d) (y t v)
      end) (Ticks.numeric ~lo:t.low ~hi:t.high ~count).values;
  C.text_align c p.left;
  let edge = ref (left t) in
  let tick i label =
    let w = measure label in
    let at = Float.max (left t) (Float.min (width t -. w -. 4. *. d) (x t i -. w *. 0.5)) in
    if at >= !edge && at +. w <= width t then begin
      C.fill_text c label at (bottom t +. 20. *. d);
      edge := at +. w +. 10. *. d
    end
  in
  let days = (time t t.hi -. time t t.lo) /. 86400. in
  let short = days > 1. && days < 7. && narrow t in
  let date i =
    let full = Ticks.format_time ~with_time:false (time t i) in
    if short then String.sub full 0 3
    else if days < 180. then String.sub full 0 (String.length full - 4)
    else full
  in
  let ticks =
    if calendar (time t t.lo) && calendar (time t t.hi) then
      Ticks.bars ~i0:t.lo ~i1:t.hi ~time:(time t)
        ~index_at:(fun time -> Curve.row_at t.curve ~time:(Float.pred time) + 1)
        ~px_per_bar:(span t /. float (rows t)) ~min_px:((if short then 32. else 78.) *. d)
    else [||]
  in
  if Array.length ticks = 0 then tick t.lo (timestamp (time t t.lo))
  else begin
    if days > 1. then tick t.lo (date t.lo);
    Array.iter (fun (k : Ticks.time_tick) ->
        let i = int_of_float k.t in
        if k.weight > 0 then tick i (date i)
        else if not short then tick i k.label) ticks
  end

(* Bucket by device pixel, including both endpoints. Join successive
   buckets by their actual last and first values. The neighbours of a
   one-row spike can both be flat, so always visit both extremes too. *)
let series t ~first ~last =
  let c = t.ctx and p = t.paint in
  let columns = Int.min (rows t) (int_of_float (span t)) in
  if Array.length t.highs < columns then begin
    let capacity = int_of_float (span t) in
    let points = Float.Array.create (8 * capacity) in
    t.highs <- Array.make capacity 0.;
    t.points <- points
  end;
  let start k =
    if k = columns then t.hi + 1
    else if columns = rows t || k = 0 then t.lo + k
    else t.lo + int_of_float (Float.ceil ((float k -. 0.5) *. float (t.hi - t.lo) /. float (columns - 1)))
  in
  let high = ref neg_infinity in
  if first < t.lo && last >= t.lo then
    high := Float_u.to_float (Curve.range t.curve ~first ~last:(t.lo - 1)).#high;
  let begin_at = ref columns and end_at = ref (-1) in
  let n = ref 0 in
  let point x y =
    Float.Array.set t.points (!n * 2) x;
    Float.Array.set t.points (!n * 2 + 1) y;
    incr n
  in
  for k = 0 to columns - 1 do
    let a = start k and b = start (k + 1) - 1 in
    let at = x t a in
    let range = Curve.range t.curve ~first:a ~last:b in
    if a <> b then begin
      point at (y t (value t a));
      point at (y t (Float_u.to_float range.#low));
      point at (y t (Float_u.to_float range.#high))
    end;
    point (x t b) (y t (value t b));
    if a <= last && b >= first then begin
      if !begin_at = columns then begin_at := k;
      end_at := k;
      let part = if a >= first && b <= last then range
        else Curve.range t.curve ~first:(Int.max first a) ~last:(Int.min last b) in
      high := Float.max !high (Float_u.to_float part.#high);
      t.highs.(k) <- y t (Float.min t.high !high)
    end
  done;
  if !end_at >= !begin_at then begin
    C.begin_path c;
    let row k = Int.min last (start (k + 1) - 1) in
    let a = Int.max first t.lo in
    C.move_to c (x t a) (y t (value t a));
    for k = !begin_at to !end_at do
      let i = row k in
      C.line_to c (x t i) (y t (value t i))
    done;
    for k = !end_at downto !begin_at do
      let i = row k in
      C.line_to c (x t i) t.highs.(k);
      (* On a sparse line, stop shading exactly where the rising
         segment crosses the old high. *)
      if k > !begin_at && t.highs.(k) < t.highs.(k - 1) then begin
        let j = row (k - 1) and old = t.highs.(k - 1) in
        let from = y t (value t j) and until = y t (value t i) in
        if from > old && until < old then
          C.line_to c (x t j +. (x t i -. x t j) *. (from -. old) /. (from -. until)) old
      end
    done;
    C.fill_style c p.down;
    C.global_alpha c 0.13; C.fill c; C.global_alpha c 1.
  end;
  let clip = { View.left = 0.; top = 0.; width = width t; height = height t } in
  C.draw_line c ~color:p.line ~width:(t.weight *. dpr t) ~clip t.points !n;
  C.fill_style c p.line;
  C.circle c (x t t.hi) (y t (value t t.hi)) (3. *. dpr t); C.fill c

let band t first last =
  let c = t.ctx and d = dpr t in
  let a = x t (Int.max first t.lo) and b = x t (Int.min last t.hi) in
  let top = top t -. 6. *. d and bottom = bottom t +. 6. *. d in
  C.fill_style c t.paint.line;
  C.global_alpha c 0.09;
  C.fill_rect c a top (b -. a) (bottom -. top);
  C.global_alpha c 1.;
  let handle at =
    C.fill_rect c (at -. 0.75 *. d) top (1.5 *. d) (bottom -. top);
    C.round_rect c (at -. 2.5 *. d) ((top +. bottom) *. 0.5 -. 10. *. d) (5. *. d) (20. *. d) (2. *. d)
  in
  if first >= t.lo then handle a;
  if last <= t.hi then handle b

let mark t (fall : Curve.fall) =
  let c = t.ctx and p = t.paint and d = dpr t in
  let peak = fall.#peak and trough = fall.#trough in
  let a = x t (Int.max t.lo peak) and b = x t (Int.min t.hi trough) in
  let high = y t (Float.min t.high (value t peak)) and low = y t (value t trough) in
  C.stroke_style c p.down; C.line_width c d;
  C.set_dash c (Paint.dash ~dpr:d 4. 3.);
  C.begin_path c; C.move_to c a high; C.line_to c b high;
  if trough <= t.hi then C.line_to c b low;
  C.stroke c; C.set_dash c p.no_dash;
  C.fill_style c p.down;
  let dot x y = C.circle c x y (3. *. d); C.fill c in
  if peak >= t.lo then dot a high;
  if trough <= t.hi then begin
    dot b low;
    let label = t.format (-. Float_u.to_float fall.#drop) in
    C.font c p.fonts.(Paint.f_axis_bold);
    let half = C.measure t.cache c ~font:Paint.f_axis_bold label *. 0.5 in
    if 2. *. half <= span t then begin
      C.text_align c p.center;
      let at = Float.max (left t +. half) (Float.min (right t -. half) b) in
      let base = if low +. 18. *. d > bottom t then high -. 11. *. d else low +. 14. *. d in
      C.halo_text c ~halo:p.bg ~width:(4. *. d) label at base
    end
  end

let draw t theme ~first ~last ~selected =
  let c = t.ctx in
  C.fill_style c t.paint.bg; C.fill_rect c 0. 0. (width t) (height t);
  Jsx.set t.footer "hidden" (Jsx.bool (first < 0 || Array.length t.bars = 0));
  if first < 0 then begin
    Array.iter (fun el -> content el "—") t.facts;
    C.text_align c t.paint.center;
    C.font c t.paint.fonts.(Paint.f_name);
    C.fill_style c t.paint.text;
    C.fill_text c "No rows yet" (width t *. 0.5) ((height t +. head t *. dpr t) *. 0.5)
  end else begin
    let fall = Curve.worst_fall t.curve ~first ~last in
    summary t theme ~first ~last ~selected fall;
    if bottom t > top t then begin
      let range = Curve.range t.curve ~first:t.lo ~last:t.hi in
      let low = Float_u.to_float range.#low and high = Float_u.to_float range.#high in
      let pad = if high > low then (high -. low) *. 0.065 else Float.max 1. (Float.abs high *. 0.01) in
      t.low <- low -. pad; t.high <- high +. pad;
      axes t;
      if selected && first <= t.hi && last >= t.lo then band t first last;
      series t ~first ~last;
      if Float_u.to_float fall.#drop > 0. && fall.#peak <= t.hi && fall.#trough >= t.lo then mark t fall
    end
  end

let inspect t ~first ~last ~cursor ~keyboard ~dragging =
  let c = t.overlay and p = t.paint and d = dpr t in
  C.clear c (width t) (height t);
  let row = ref "" in
  if cursor >= t.lo && cursor <= t.hi && bottom t > top t then begin
    let at = x t cursor and v = value t cursor in
    C.line_width c 1.; C.stroke_style c p.crosshair;
    C.begin_path c; C.vline c at (top t) (bottom t); C.stroke c;
    C.fill_style c p.line; C.circle c at (y t v) (4. *. d); C.fill c;
    if not dragging then begin
      let start = if cursor >= first && cursor <= last then first else t.lo in
      let high = Float_u.to_float (Curve.range t.curve ~first:start ~last:cursor).#high in
      let lines = [timestamp (time t cursor); "Profit  " ^ t.format v;
                   if high = v then "At the high" else t.format (high -. v) ^ " below the high"] in
      if keyboard then
        row := String.concat ". " (("Row " ^ Text.group (string_of_int (cursor + 1))) :: lines) ^ ". ";
      C.font c p.fonts.(Paint.f_axis_bold);
      let measure = C.measure t.cache c ~font:Paint.f_axis_bold in
      let w = List.fold_left (fun w s -> Float.max w (measure s)) 0. lines +. 22. *. d in
      let on_left = at > (left t +. right t) *. 0.5 in
      let pos = if on_left then left t else Float.max (left t) (right t -. w) in
      let edge = value t (if on_left then t.lo else t.hi) in
      let obscures = at >= pos && at <= pos +. w in
      let avoid = if obscures then v else edge in
      let top = if y t avoid < top t +. 80. *. d then Float.max (top t) (bottom t -. 67. *. d) else top t in
      C.fill_style c p.label_bg; C.round_rect c pos top w (67. *. d) (4. *. d);
      C.text_baseline c p.middle; C.text_align c p.left; C.fill_style c p.label_text;
      List.iteri (fun k s -> C.fill_text c s (pos +. 11. *. d) (top +. (16. +. 17. *. float k) *. d)) lines
    end
  end;
  let words = !row ^ t.selection in
  if not dragging && not (String.equal words t.said) then (t.said <- words; content t.status words)
