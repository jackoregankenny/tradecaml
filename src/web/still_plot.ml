open Tradecaml
open Plot_dom
module C = Canvas
let box = Float_u.to_float

type t = {
  surface : Surface.t;
  ctx : C.t;
  overlay : C.t;
  cache : C.measure;
  history : Still.t;
  format : float -> string;
  unit : string;
  label : int -> string;
  headline : Jsx.t;
  detail : Jsx.t;
  reading : Jsx.t;
  lines : Jsx.t array;
  status : Jsx.t;
  mutable meaning : string;
  mutable said : string;
  mutable paint : Paint.t;
  mutable n : int;
  mutable averages : Float.Array.t;
  mutable extremes : Float.Array.t;
  mutable scale : float;
  mutable low : float;
  mutable high : float;
  mutable decades : float;
}

let create surface theme history format unit label =
  let root = Surface.root surface in
  attr root "role" "application";
  attr root "aria-label" "Live against backtest. Left and right inspect. Home and End jump. Escape clears.";
  styles root ["fontVariantNumeric","tabular-nums"; "outlineOffset","-2px"];
  let block () =
    let el = append root "div" in
    styles el ["position","absolute"; "pointerEvents","none"; "overflow","hidden"; "overflowWrap","anywhere"];
    el
  in
  let headline = block () and detail = block () and reading = block () in
  let status = status root in
  styles headline ["fontWeight","600"; "letterSpacing","-0.02em"];
  styles reading ["padding","9px 11px"; "borderRadius","4px"; "fontSize","12px"; "lineHeight","17px"];
  let lines = Array.init 4 (fun _ -> let el = append reading "div" in truncate el; el) in
  Jsx.style lines.(0) "fontWeight" "600";
  styles lines.(2) ["whiteSpace","normal"; "maxHeight","34px"];
  { surface; ctx = C.get (Surface.layer surface 0); overlay = C.get (Surface.layer surface 1);
    cache = C.measure_cache (); history; format; unit; label; headline; detail; reading; lines; status;
    meaning = ""; said = ""; paint = Paint.make theme 1.; n = 0; averages = Float.Array.create 0;
    extremes = Float.Array.create 0; scale = 1.; low = 0.; high = 0.; decades = 2. }

(* Six numbers per complete block save scanning old rows at each
   repaint. A partial block at either end of a pixel is read directly. *)
let block = 32
let low t i = box (Still.gap_at t.history i).#low
let high t i = box (Still.gap_at t.history i).#high
let range t offset get a b =
  let lo = ref infinity and hi = ref neg_infinity and i = ref a in
  let visit v = if v < !lo then lo := v; if v > !hi then hi := v in
  while !i < b do
    if offset >= 0 && !i mod block = 0 && b - !i >= block then begin
      let pos = 6 * (!i / block) + offset in
      visit (Float.Array.get t.extremes pos);
      visit (Float.Array.get t.extremes (pos + 1));
      i := !i + block
    end else (visit (get !i); incr i)
  done;
  !lo, !hi

let update t =
  let n = Still.length t.history in
  if n > Float.Array.length t.averages then begin
    let a = Float.Array.create (Int.max n (2 * t.n)) in
    Float.Array.blit t.averages 0 a 0 t.n;
    let extremes = Float.Array.create (6 * (Float.Array.length a / block)) in
    Float.Array.blit t.extremes 0 extremes 0 (Float.Array.length t.extremes);
    t.extremes <- extremes;
    t.averages <- a
  end;
  let mean = ref (if t.n = 0 then 0. else Float.Array.get t.averages (t.n - 1)) in
  for i = t.n to n - 1 do
    let v = box (Still.result t.history i) and count = float (i + 1) in
    let delta = v -. !mean in
    mean := (if Float.is_finite delta then !mean +. delta /. count
             else !mean *. (float i /. count) +. v /. count);
    Float.Array.set t.averages i !mean;
    if (i + 1) mod block = 0 then begin
      let cache offset get =
        let lo, hi = range t (-1) get (i + 1 - block) (i + 1) in
        let pos = 6 * (i / block) + offset in
        Float.Array.set t.extremes pos lo; Float.Array.set t.extremes (pos + 1) hi
      in
      cache 0 (low t);
      cache 2 (high t);
      cache 4 (Float.Array.get t.averages)
    end
  done;
  t.n <- n

let dpr t = Surface.dpr t.surface
let width t = Surface.px_width t.surface
let height t = Surface.px_height t.surface
let narrow t = Surface.width t.surface < 640.
let short t = Surface.height t.surface < 390.
let margin t = if narrow t then 12. else 20.
let left t = Float.round (margin t *. dpr t)
let right t = width t -. Float.round ((if narrow t then 80. else 100.) *. dpr t)
let span t = Float.max 1. (right t -. left t)
let top t = (if short t then 76. else if Surface.width t.surface < 695. then 160. else 126.) *. dpr t
let bottom t = height t -. (if short t then 24. else 34.) *. dpr t
let space t = (if short t then 32. else 58.) *. dpr t
let middle t = top t +. (bottom t -. top t -. space t) *. 0.6
let lower t = middle t +. space t
let x t i = left t +. span t *. (if t.n = 1 then 0.5 else float i /. float (t.n - 1))
let y t v = top t +. (middle t -. top t) *. ((t.high -. v /. t.scale) /. (t.high -. t.low))
let level t power = bottom t -. (bottom t -. lower t) *. (power /. t.decades)
let chance t i = box (Still.chance_at t.history i)
let odds t i = level t (-.log10 (chance t i))

let restyle t (theme : Theme.t) =
  t.paint <- Paint.make theme (dpr t);
  C.clear_measures t.cache;
  let small = Surface.width t.surface < 695. and tiny = short t and pad = px (margin t) in
  styles (Surface.root t.surface) ["fontFamily",theme.font; "color",Theme.css theme.text_strong];
  styles t.headline ["top",(if tiny then "6px" else "15px"); "left",pad; "right",pad;
    "fontSize",(if tiny then "16px" else if small then "20px" else "24px");
    "lineHeight",(if tiny then "19px" else if small then "24px" else "30px");
    "maxHeight",(if tiny then "38px" else if small then "48px" else "30px")];
  styles t.detail ["top",(if small then "68px" else "49px"); "left",pad; "right",pad;
    "fontSize",(if small then "13px" else "14px"); "lineHeight","18px"; "maxHeight",(if small then "54px" else "36px");
    "color",Theme.css theme.text; "display",(if tiny then "none" else "block")];
  styles t.reading ["background",Theme.css theme.label_bg; "color",Theme.css theme.label_text]

let article unit =
  (match String.lowercase_ascii unit with
   | "hour" -> "an "
   | s when String.length s > 0 && String.contains "aeio" s.[0] -> "an "
   | _ -> "a ") ^ unit

let gap t lo hi =
  let amount v = t.format (Float.abs v) in
  let end_at v = amount v ^ (if v < 0. then " less" else " more") in
  if not (Float.is_finite lo) then
    if not (Float.is_finite hi) then "Too early to tell"
    else if hi < 0. then "At least " ^ end_at hi else if hi = 0. then "No more" else "At most " ^ end_at hi
  else if not (Float.is_finite hi) then
    if lo < 0. then "At most " ^ end_at lo else if lo = 0. then "No less" else "At least " ^ end_at lo
  else if lo = 0. && hi = 0. then "No difference"
  else if hi <= 0. then amount hi ^ " to " ^ end_at lo
  else if lo >= 0. then amount lo ^ " to " ^ end_at hi
  else end_at lo ^ " to " ^ end_at hi

let summary t alarm =
  let #{ low; high } : Still.gap = Still.gap t.history in
  let a = box low and b = box high in
  let #{ from; worse } : Still.change = Still.change t.history in
  let state = if t.n = 0 then "No live results yet." else if not alarm then "No sign of a change."
    else "It has changed for the " ^ (if worse then "worse" else "better") in
  let title = if not alarm then state else if String.length t.unit > 24 then state ^ "."
    else state ^ ", probably around " ^ t.unit ^ " " ^ string_of_int (from + 1) ^ "." in
  let early = "Too early to say how much it might have changed." in
  let detail =
    if t.n = 0 then ""
    else if a = 0. && b = 0. then "It earns the same as the backtest."
    else if Float.is_finite a && Float.is_finite b then
      "After " ^ Text.group (string_of_int t.n) ^ " " ^ t.unit ^ (if t.n = 1 then "" else "s") ^
      " it could be earning " ^ gap t a b ^ " " ^ article t.unit ^ " than the backtest."
    else if alarm && (Float.is_finite a || Float.is_finite b) then
      "It could be earning " ^ String.uncapitalize_ascii (gap t a b) ^ " " ^ article t.unit ^ " than the backtest."
    else early
  in
  content t.headline title; content t.detail detail;
  attr t.headline "title" title; attr t.detail "title" detail;
  let meaning = state ^ (if String.equal detail early then early else "") in
  if not (String.equal meaning t.meaning) then begin
    t.meaning <- meaning;
    content t.status (title ^ " " ^ detail)
  end

(* Keep the scale while there is headroom. Normalise first so a span
   across two extremely large amounts cannot overflow. *)
let fit t =
  let #{ low; high } : Still.gap = Still.gap t.history in
  let zero = Float.min 0. (-.box (Still.expected t.history)) in
  let finite v = if Float.is_finite v then v else 0. in
  let first = if t.n = 0 then 0. else finite (Float.Array.get t.averages 0 -. box (Still.expected t.history)) in
  let bound v = if Float.is_finite v then v else first in
  let lo = bound (box low) and hi = bound (box high) in
  let a = Float.min zero (Float.min lo hi) and b = Float.max 0. (Float.max lo hi) in
  let size = Float.max (-.a) b in
  let size = if size = 0. then 1. else size in
  let range = t.high -. t.low in
  if range = 0. || a /. t.scale < t.low +. 0.06 *. range || b /. t.scale > t.high -. 0.06 *. range
     || (b /. t.scale -. a /. t.scale < 0.32 *. range && b > a) then begin
    t.scale <- size;
    t.low <- Float.min (-0.35) (Float.floor (a /. size *. 5.) /. 5. -. 0.25);
    t.high <- Float.max 0.65 (Float.ceil (b /. size *. 5.) /. 5. +. 0.25)
  end;
  t.decades <- Float.max 2. (Float.ceil (-.log10 (box (Still.chance t.history)) +. 0.15))

let crossing t =
  let rec search a b =
    if a = b then a else
    let m = a + (b - a) / 2 in
    if chance t m <= 0.05 then search a m else search (m + 1) b
  in
  search 0 t.n

let power n =
  let digits = [| "⁰"; "¹"; "²"; "³"; "⁴"; "⁵"; "⁶"; "⁷"; "⁸"; "⁹" |] in
  let rec write i = if i = 0 then "10" else write (i / 10) ^ digits.(i mod 10) in
  write n

let count v =
  if v >= 1e6 then
    let exponent = Float.floor (log10 v) in
    let mantissa = v /. (10. ** exponent) in
    (if mantissa < 1.005 then "" else Text.fixed 2 mantissa ^ " × ") ^ power (int_of_float exponent)
  else if v >= 999.5 && v < 9999.5 then
    let s = Text.fixed 0 v in String.sub s 0 1 ^ "," ^ String.sub s 1 3
  else Text.number ~decimals:0 v

(* In one pixel the order of the extremes is invisible. The joins
   between pixels still need the true first and last observations. *)
let series t alarm colour =
  let c = t.ctx and p = t.paint and d = dpr t in
  let ink =
    if alarm = t.n then p.line else
    let at = Jsx.num (x t alarm) and zero = Jsx.num 0. in
    let g = Jsx.meth (Jsx.inj c) "createLinearGradient" [| at; zero; Jsx.num (x t alarm +. 1.); zero |] in
    let stop pos col = ignore (Jsx.meth g "addColorStop" [| Jsx.num pos; col |]) in
    stop 0. p.line; stop 1. colour; g
  in
  let columns = Int.min t.n (int_of_float (span t) + 1) in
  let first k =
    if k = columns then t.n else if columns = t.n || k = 0 then k
    else int_of_float (Float.ceil ((float k -. 0.5) *. float (t.n - 1) /. span t))
  in
  let trace reverse offset base get =
    for j = 0 to columns - 1 do
      let k = if reverse then columns - 1 - j else j in
      let a = first k and b = first (k + 1) - 1 in
      let at = if columns = t.n then x t k else left t +. float k in
      let point v =
        let pad = if offset = 4 then 1e5 else 4. *. d in
        C.line_to c at (Float.max (top t -. pad) (Float.min (middle t +. pad) (y t (v -. base))))
      in
      point (get (if reverse then b else a));
      if b > a then begin
        if b > a + 1 then begin
          let lo, hi = range t offset get (a + 1) b in
          point lo; point hi
        end;
        point (get (if reverse then a else b))
      end
    done
  in
  let expected = box (Still.expected t.history) in
  let clip = { View.left = left t; top = top t; width = span t; height = middle t -. top t } in
  C.clipped c clip (fun () ->
      Jsx.set (Jsx.inj c) "lineJoin" (Jsx.str "round");
      C.begin_path c;
      if t.n = 1 then C.rect c (left t) (top t) (span t) (middle t -. top t)
      else (trace false 2 0. (high t); trace true 0 0. (low t));
      C.global_alpha c 0.16; C.fill_style c ink; C.fill c; C.global_alpha c 1.;
      C.stroke_style c ink; C.line_width c (1.35 *. d);
      if t.n > 1 then C.stroke c;
      C.begin_path c; trace false 4 expected (Float.Array.get t.averages);
      C.stroke_style c p.text_strong; C.line_width c (1.2 *. d); C.stroke c);
  C.clipped c { clip with top = lower t -. d; height = bottom t -. lower t +. 2. *. d } (fun () ->
      C.begin_path c; C.move_to c (x t 0) (odds t 0);
      for k = 1 to columns do
        let i = first k - 1 in
        let at = x t i in
        if k > 1 then C.line_to c at (odds t (first (k - 1) - 1));
        C.line_to c at (odds t i)
      done;
      C.stroke_style c ink; C.line_width c (1.8 *. d); C.stroke c);
  let dot at v ink = C.fill_style c ink; C.circle c at v (3. *. d); C.fill c in
  let last = t.n - 1 in
  let v = y t (Float.Array.get t.averages last -. expected) in
  if v >= top t && v <= middle t then dot (x t last) v p.text_strong;
  dot (x t last) (odds t last) colour;
  if alarm < t.n then dot (x t alarm) (level t (log10 20.)) p.text_strong

let axes t alarm =
  let c = t.ctx and p = t.paint and d = dpr t in
  let l = left t and r = right t and edge = width t -. margin t *. d in
  let text font ink align s x y room =
    C.font c p.fonts.(font);
    if C.measure t.cache c ~font s <= room then begin
      C.text_align c align; C.fill_style c ink;
      C.halo_text c ~halo:p.bg ~width:(3. *. d) s x y
    end
  in
  let axis = text Paint.f_axis p.text and bold = text Paint.f_axis_bold p.text_strong in
  let title = text Paint.f_name p.text_strong p.left in
  let offset = (if short t then 16. else 20.) *. d in
  let caption = if String.length t.unit > 24 then "Live minus backtest" else "Live minus backtest, per " ^ t.unit in
  title caption l (top t -. offset) (if narrow t then edge -. l else edge -. l -. 120. *. d);
  title "How sure we are that it changed" l (lower t -. offset) (edge -. l);
  if not (narrow t) then axis p.right "━  Average so far" edge (top t -. offset) (edge -. l -. 350. *. d);
  let line ink v =
    C.stroke_style c ink; C.line_width c d;
    C.begin_path c; C.hline c l r v; C.stroke c
  in
  let zero = y t 0. and even = y t (-.box (Still.expected t.history)) in
  let amount v label =
    let at = y t v in
    C.set_dash c (Paint.dash ~dpr:d 4. 4.); line p.crosshair at; C.set_dash c p.no_dash;
    bold p.left label (l +. 5. *. d) at (span t);
    axis p.right (t.format v) edge at (edge -. r -. 6. *. d)
  in
  let separated = even -. zero > 16. *. d in
  amount 0. "Same as the backtest";
  if separated then amount (-.box (Still.expected t.history)) "Backtest profit gone"
  else if even > zero then line p.crosshair even;
  let tick v =
    let at = y t v in
    if Float.abs (at -. zero) > 18. *. d && (not separated || Float.abs (at -. even) > 18. *. d) then
      axis p.right (t.format v) edge at (edge -. r -. 6. *. d)
  in
  if not (short t) then begin
    let range = Ticks.numeric ~lo:(t.low *. t.scale) ~hi:(t.high *. t.scale) ~count:(int_of_float ((middle t -. top t) /. (36. *. d))) in
    Array.iter tick range.values
  end;
  let threshold = level t (log10 20.) in
  let ratio y s strong =
    line (if strong then p.crosshair else p.grid_strong) y;
    (if strong then bold else axis) p.right ("1 in " ^ s) edge y (edge -. r -. 4. *. d)
  in
  ratio threshold "20" true;
  if bottom t -. threshold >= 13. *. d then ratio (bottom t) "1" false;
  let previous = ref threshold in
  for i = 2 to int_of_float t.decades do
    let at = level t (float i) in
    if !previous -. at > 20. *. d then begin
      let s = if i >= 6 || (narrow t && i >= 4) then power i else count (10. ** float i) in
      ratio at s false; previous := at
    end
  done;
  let tag at v s =
    let flip = at > (l +. r) *. 0.5 in
    let pos = at +. (if flip then -7. else 7.) *. d in
    bold (if flip then p.right else p.left) s pos v (if flip then pos -. l else r -. pos)
  in
  if alarm < t.n then begin
    let i = (Still.change t.history).#from in
    let at = x t i in
    C.stroke_style c p.crosshair; C.line_width c d;
    C.set_dash c (Paint.dash ~dpr:d 3. 3.);
    C.begin_path c; C.vline c at (top t) (middle t); C.vline c at (lower t) (bottom t); C.stroke c;
    C.set_dash c p.no_dash;
    if not (short t) then tag at (middle t +. 12. *. d) ("Change? " ^ t.label i);
    tag (x t alarm) (threshold -. 10. *. d) ("Alarm · " ^ t.label alarm)
  end;
  let steps = Int.min (t.n - 1) (Int.max 1 (int_of_float (span t /. (135. *. d)))) in
  for k = 0 to steps do
    let i = int_of_float (Float.round (float k *. float (t.n - 1) /. float (Int.max 1 steps))) in
    let align = if steps = 0 then p.center else if k = 0 then p.left else if k = steps then p.right else p.center in
    axis align (t.label i) (x t i) (bottom t +. (if short t then 14. else 19.) *. d)
      (span t /. float (Int.max 1 steps) *. (if k = 0 || k = steps then 0.55 else 0.8))
  done

let draw t =
  let c = t.ctx and p = t.paint and alarm = crossing t in
  summary t (alarm < t.n);
  C.fill_style c p.bg; C.fill_rect c 0. 0. (width t) (height t);
  C.text_baseline c p.middle;
  if bottom t > top t +. space t then begin
    fit t;
    let colour = if alarm = t.n then p.line else if (Still.change t.history).#worse then p.down else p.up in
    if t.n > 0 then series t alarm colour;
    axes t alarm
  end

let inspect t i keyboard =
  let c = t.overlay and p = t.paint and d = dpr t in
  C.clear c (width t) (height t);
  Jsx.set t.reading "hidden" (Jsx.bool (i < 0));
  if not keyboard && not (String.equal t.said "") then begin
    t.said <- ""; content t.status (Jsx.to_string (Jsx.get t.headline "textContent"))
  end;
  if i >= 0 then begin
    let at = x t i and #{ low; high } : Still.gap = Still.gap_at t.history i in
    let lines = [| t.label i; "Result  " ^ t.format (box (Still.result t.history i));
                   gap t (box low) (box high); "1 in " ^ count (1. /. chance t i) |] in
    C.stroke_style c p.crosshair; C.line_width c d;
    C.begin_path c; C.vline c at (top t) (bottom t); C.stroke c;
    C.fill_style c p.text_strong;
    let dot v = C.circle c at v (3. *. d); C.fill c in
    dot (odds t i);
    List.iter (fun v -> let v = y t v in if v >= top t && v <= middle t then dot v) [box low; box high];
    let left_side = at > width t *. 0.5 in
    let pos = px (margin t) in
    styles t.reading ["top", px (top t /. d); "left",(if left_side then pos else "auto");
      "right",(if left_side then "auto" else pos); "maxWidth",px (Surface.width t.surface *. 0.5 -. margin t -. 32.)];
    Array.iter2 content t.lines lines;
    if keyboard then begin
      let words = "Row " ^ string_of_int (i + 1) ^ ". " ^ String.concat ". " (Array.to_list lines) in
      if not (String.equal words t.said) then (t.said <- words; content t.status words)
    end
  end
