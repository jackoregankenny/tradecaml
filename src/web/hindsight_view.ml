open Tradecaml
module M = Ui.Fill_map
module C = Canvas

(* The plot spans whole ticks, from low - 0.5 to low + rows - 0.5.
   The image, touch samples and pointer all use the same column centres.
   Only the overlay changes on pointer motion. A pin keeps data coordinates,
   and is also written out in [status] for screen readers. *)
type t = {
  map : M.t;
  surface : Surface.t;
  base : C.t;
  overlay : C.t;
  frame : Frame.t;
  image : Jsx.t;
  status : Jsx.t;
  view : View.t;
  plot : View.rect;
  cache : C.measure;
  format : int -> string;
  mutable theme : Theme.t;
  mutable paint : Paint.t;
  mutable mode : M.mode;
  mutable colours : float array;
  mutable codes : int array;
  mutable data : Jsx.t;  (* the image's ImageData, and its pixels as words *)
  mutable pixels : Jsx.t;
  mutable events : int array;
  mutable low : int;
  mutable rows : int;
  mutable following : bool;
  mutable auto_price : bool;
  mutable drawn : int;
  mutable horizon : float;
  mutable pointer : (float * float) option;
  mutable pin : (float * int) option;
  mutable said : string;
  mutable detach : (unit -> unit) list;
}

let resize = 1
let repaint t = Frame.invalidate t.frame 2
let changed t = Frame.request t.frame
let dpr t = Surface.dpr t.surface
let width t = Surface.px_width t.surface
let height t = Surface.px_height t.surface
let px t = View.px t.view t.plot
let py t = View.py t.view t.plot
let first t = M.time t.map 0
let latest t = M.time t.map (M.length t.map - 1)
let columns t = Array.length t.events
let step t = View.span_x t.view /. float (columns t)
let centre t i = t.view.x0 +. (float i +. 0.5) *. step t

(* Packed RGBA as in the chart heatmap. Keep neutral fills faintly
   visible, pending fills blue and unfilled time the background colour. *)
external set_pixel : Jsx.t -> int -> float -> unit = "caml_js_set"

let colours (theme : Theme.t) mode =
  let bg = theme.background in
  let tint (c : Theme.rgba) a =
    let channel x y = Float.round (255. *. (x +. a *. (y -. x))) in
    channel bg.r c.r +. 256. *. channel bg.g c.g +. 65536. *. channel bg.b c.b +. 4278190080.
  in
  Array.init (128 + (match mode with M.Outcome -> 127 | Wait -> 36001)) (fun i ->
      let n = i - 128 in
      if n = M.blank then tint bg 0.
      else if n = M.pending then tint theme.line 0.24
      else match mode with
        | Outcome when n = 0 -> tint theme.text 0.14
        | Outcome ->
            let ticks = 0.5 *. float (abs n) in
            tint (if n > 0 then theme.up else theme.down) (0.13 +. 0.72 *. ticks /. (ticks +. 4.))
        | Wait -> tint theme.line (0.13 +. 0.75 *. log (1. +. float n) /. log 36001.))

let set_theme t theme =
  t.theme <- theme;
  t.paint <- Paint.make theme (dpr t);
  C.clear_measures t.cache;
  t.colours <- colours theme t.mode;
  repaint t

let set_mode t mode =
  match t.mode, mode with
  | M.Outcome, M.Outcome | M.Wait, M.Wait -> ()
  | _ -> t.mode <- mode; t.colours <- colours t.theme mode; repaint t

let layout t =
  ignore (Surface.layout t.surface);
  let d = dpr t in
  t.paint <- Paint.make t.theme d;
  C.clear_measures t.cache;
  t.plot.width <- Float.max 1. (width t -. Float.round (65. *. d));
  t.plot.height <- Float.max 1. (height t -. Float.round (26. *. d));
  t.events <- Array.make (Int.max 1 (Int.min 2000 (int_of_float (t.plot.width /. d)))) 0;
  Jsx.set t.image "width" (Jsx.int (columns t));
  t.data <- Jsx.null

let bounds t =
  let v = t.view in
  let span = Float.max 1. (latest t -. first t) in
  let seconds = if t.following then Float.min 1800. span else Float.min span (View.span_x v) in
  v.x1 <- (if t.following then latest t else Float.min (latest t) (Float.max (first t +. seconds) v.x1));
  v.x0 <- v.x1 -. seconds;
  let lo = ref max_int and hi = ref min_int in
  for x = 0 to columns t - 1 do
    let i = M.at t.map (centre t x) in
    t.events.(x) <- i;
    if i >= 0 then begin
      let fit p =
        lo := Int.min !lo p;
        hi := Int.max !hi p
      in
      let b = M.bid t.map i and a = M.ask t.map i in
      if b <> min_int then fit b;
      if a <> max_int then fit a
    end
  done;
  (* A different sample of a short-lived high must not bounce the
     entire price axis on every live frame. Keep a two-tick margin. *)
  if t.auto_price && !lo <= !hi then begin
    let range = float !hi -. float !lo in
    let rows = int_of_float (Float.min 512. (Float.max 24. (range +. 9.))) in
    if !lo < t.low + 2 || !hi >= t.low + t.rows - 2 || rows + 8 < t.rows then begin
      t.rows <- rows;
      t.low <- !lo + int_of_float (Float.floor ((range -. float (rows - 1)) *. 0.5))
    end
  end;
  v.y0 <- float t.low -. 0.5;
  v.y1 <- v.y0 +. float t.rows

let image t =
  let w = columns t and h = t.rows in
  if Array.length t.codes < w * h then t.codes <- Array.make (w * h) 0;
  M.raster t.map ~mode:t.mode ~start:t.view.x0 ~stop:t.view.x1 ~low:t.low ~columns:w ~rows:h ~dst:t.codes;
  let ctx = Jsx.meth t.image "getContext" [| Jsx.str "2d" |] in
  if Jsx.is_nullish t.data || Jsx.to_int (Jsx.get t.image "height") <> h then begin
    Jsx.set t.image "height" (Jsx.int h);
    t.data <- Jsx.meth ctx "createImageData" [| Jsx.int w; Jsx.int h |];
    t.pixels <- Jsx.new_ (Jsx.get Jsx.global "Uint32Array") [| Jsx.get (Jsx.get t.data "data") "buffer" |]
  end;
  for y = 0 to h - 1 do
    let offset = (h - 1 - y) * w in
    for x = 0 to w - 1 do
      set_pixel t.pixels (offset + x) t.colours.(128 + t.codes.(y * w + x))
    done
  done;
  ignore (Jsx.meth ctx "putImageData" [| t.data; Jsx.int 0; Jsx.int 0 |]);
  C.smoothing t.base false;
  C.draw_image t.base t.image 0. 0. t.plot.width t.plot.height

let touch t get missing =
  let c = t.base and previous = ref missing in
  C.begin_path c;
  for x = 0 to columns t - 1 do
    let i = t.events.(x) in
    let p = if i < 0 then missing else get t.map i in
    if p <> !previous then begin
      let edge = Float.floor (float x *. t.plot.width /. float (columns t)) +. 0.5 in
      let y tick = Float.floor (py t (float tick)) +. 0.5 in
      if !previous <> missing then C.line_to c edge (y !previous);
      if p <> missing then (if !previous = missing then C.move_to else C.line_to) c edge (y p);
      previous := p
    end
  done;
  if !previous <> missing then C.line_to c t.plot.width (Float.floor (py t (float !previous)) +. 0.5);
  C.stroke c

let axes t =
  let c = t.base and p = t.paint and v = t.view and d = dpr t and r = t.plot in
  C.font c p.fonts.(Paint.f_axis);
  C.fill_style c p.text;
  C.text_baseline c p.middle;
  C.text_align c p.center;
  C.stroke_style c p.grid;
  C.line_width c 1.;
  C.begin_path c;
  let ticks = Ticks.time ~x0:v.x0 ~x1:v.x1 ~px_per_sec:(r.width /. View.span_x v) ~min_px:(82. *. d) in
  Array.iter (fun (tick : Ticks.time_tick) ->
      let x = px t tick.t in
      if x > 28. *. d && x < r.width -. 12. *. d then begin
        C.vline c x 0. r.height;
        C.fill_text c tick.label x (r.height +. 13. *. d)
      end) ticks;
  C.text_align c p.right;
  let count = Int.max 1 (Int.min t.rows (int_of_float (r.height /. (34. *. d)))) in
  let prices = Ticks.numeric ~lo:v.y0 ~hi:v.y1 ~count in
  Array.iter (fun price ->
      let y = py t price in
      if y >= 9. *. d && y <= r.height -. 9. *. d then begin
        C.hline c 0. r.width y;
        C.fill_text c (t.format (int_of_float price)) (width t -. 9. *. d) y
      end) prices.values;
  C.stroke c;
  C.stroke_style c p.border;
  C.begin_path c;
  C.hline c 0. r.width r.height;
  C.vline c r.width 0. r.height;
  C.stroke c

let background t =
  let c = t.base in
  C.fill_style c t.paint.bg;
  C.fill_rect c 0. 0. (width t) (height t);
  if M.length t.map > 0 then begin
    bounds t;
    image t;
    axes t;
    C.clipped c t.plot (fun () ->
        C.stroke_style c t.paint.text_strong;
        C.line_width c (Float.max 1. (Float.floor (dpr t *. 0.8)));
        touch t M.bid min_int;
        touch t M.ask max_int)
  end

let pick t (x, y) =
  if x < 0. || y < 0. || x >= t.plot.width || y >= t.plot.height || M.length t.map = 0 then None
  else
    let col = int_of_float (x *. float (columns t) /. t.plot.width) in
    let row = int_of_float (y *. float t.rows /. t.plot.height) in
    Some (centre t col, t.low + t.rows - 1 - row)

let readout t y line1 line2 =
  let c = t.overlay and p = t.paint and d = dpr t in
  let font = Paint.f_axis_bold in
  C.font c p.fonts.(font);
  C.text_baseline c p.middle;
  C.text_align c p.left;
  let measure = C.measure t.cache c ~font in
  let w = Float.max (measure line1) (measure line2) +. 22. *. d and h = 47. *. d in
  let left = 10. *. d and top = if y > t.plot.height *. 0.5 then 10. *. d else t.plot.height -. h -. 10. *. d in
  C.fill_style c p.label_bg;
  C.round_rect c left top w h (5. *. d);
  C.fill_style c p.label_text;
  C.fill_text c line1 (left +. 11. *. d) (top +. 15. *. d);
  C.fill_text c line2 (left +. 11. *. d) (top +. 32. *. d)

let trace t fill =
  let c = t.overlay and m = t.map in
  let stop = Float.min t.view.x1 (Float.min (latest t) (fill +. M.horizon m)) in
  let start = Float.max t.view.x0 fill in
  if start <= stop then begin
    let previous = ref nan in
    C.begin_path c;
    for i = M.at m start to M.at m stop do
      let mid = M.mid m i in
      if mid <> !previous && (Float.is_finite mid || Float.is_finite !previous) then begin
        let x = px t (Float.max start (M.time m i)) in
        if Float.is_finite !previous then C.line_to c x (py t !previous);
        if Float.is_finite mid then (if Float.is_nan !previous then C.move_to else C.line_to) c x (py t mid);
        previous := mid
      end
    done;
    if Float.is_finite !previous then C.line_to c (px t stop) (py t !previous);
    C.stroke_style c t.paint.line;
    C.stroke c;
    if Float.is_finite !previous then begin
      C.fill_style c t.paint.line;
      C.circle c (px t stop) (py t !previous) (2.5 *. dpr t);
      C.fill c
    end
  end

let order_at t time price =
  let i = M.at t.map time in
  if i >= 0 && time <= latest t && Float.is_finite (M.mid t.map i) then Some (M.probe t.map ~time ~price ()) else None

(* When it ended, or the latest time if it has not, and two lines about it. *)
let describe t (order : M.order) =
  let label = (match order.side with Buy -> "Buy " | Sell -> "Sell ") ^ t.format order.price in
  match order.result with
  | Never -> latest t, label, "No fill yet"
  | Marketable -> order.placed, label, "Marketable"
  | Filled f ->
      let h = M.horizon t.map in
      let horizon = Text.fixed (if h = Float.floor h then 0 else 1) h ^ " s" in
      let move =
        if f.time +. h > latest t then "Waiting for " ^ horizon ^ " mid"
        else if Float.is_nan f.markout then "No mid at " ^ horizon
        else
          (if f.markout > 0. then "+" else if f.markout < 0. then "\u{2212}" else "")
          ^ Text.fixed 1 (Float.abs f.markout) ^ " ticks after " ^ horizon
      in
      f.time, label ^ "  ·  waited " ^ Text.fixed 1 f.wait ^ " s", move

let ghost t (order : M.order) =
  let c = t.overlay and end_time, line1, line2 = describe t order in
  let x = px t order.placed and y = py t (float order.price) and d = dpr t in
  C.clipped c t.plot (fun () ->
      let xe = px t end_time in
      C.stroke_style c t.paint.crosshair;
      C.line_width c 1.;
      C.begin_path c; C.vline c x 0. t.plot.height; C.stroke c;
      C.begin_path c; C.hline c x xe y;
      C.stroke_style c t.paint.label_bg;
      C.line_width c (3. *. d); C.stroke c;
      C.stroke_style c t.paint.label_text;
      C.line_width c (1.5 *. d); C.stroke c;
      C.fill_style c t.paint.label_text;
      C.fill_rect c (x -. 2. *. d) (y -. 3. *. d) (4. *. d) (6. *. d);
      match order.result with
      | Filled _ ->
          C.circle c xe y (4. *. d); C.fill c;
          C.stroke_style c t.paint.label_bg; C.stroke c;
          trace t end_time
      | _ -> ());
  readout t y line1 line2

(* Only a pinned order: announcing every one under the pointer is noise. *)
let announce t order =
  let words = match t.pin, order with
    | None, _ -> ""
    | Some _, None -> "No market there"
    | Some _, Some (o : M.order) ->
        let _, line1, line2 = describe t o in
        (Ticks.label_for ~unit_:(Seconds 1.) o.placed).label ^ ", " ^ line1 ^ ", " ^ line2
  in
  if words <> t.said then begin
    t.said <- words;
    Jsx.set t.status "textContent" (Jsx.str words)
  end

let draw t _ dirty =
  if dirty land resize <> 0 then layout t;
  if dirty <> 0 || t.drawn <> M.length t.map || t.horizon <> M.horizon t.map then begin
    background t;
    t.drawn <- M.length t.map;
    t.horizon <- M.horizon t.map
  end;
  C.clear t.overlay (width t) (height t);
  let selected = match t.pin with Some _ -> t.pin | None -> Option.bind t.pointer (pick t) in
  let order = Option.bind selected (fun (time, price) -> order_at t time price) in
  Option.iter (ghost t) order;
  announce t order;
  false

let listen t =
  let root = Surface.root t.surface and v = t.view in
  let on name f =
    let k = "on" ^ name in
    Jsx.set root k (Jsx.fn1 f);
    fun () -> Jsx.set root k Jsx.null
  in
  let pos e =
    let x, y = Pointer.pos root e in
    x *. dpr t, y *. dpr t
  in
  let prevent e = ignore (Jsx.meth e "preventDefault" [||]) in
  let reset () =
    t.following <- true; t.auto_price <- true; t.pin <- None;
    t.rows <- 24; t.low <- -12;
    repaint t
  in
  let zoom x factor =
    let span = View.span_x v in
    if t.plot.width > 0. && M.length t.map > 0 then begin
      let limit = Float.max 1. (latest t -. first t) in
      let seconds = Float.min limit (Float.max 1. (span *. factor)) in
      if seconds <> span then begin
        View.zoom_x v ~anchor:(View.x_of_px v t.plot x) ~factor:(seconds /. span);
        t.following <- false;
        repaint t
      end
    end
  in
  let pan seconds ticks =
    if seconds <> 0. then (View.pan_x v seconds; t.following <- false);
    if ticks <> 0 then begin
      t.auto_price <- false;
      t.low <- Int.max (min_int / 2) (Int.min (max_int / 2) (t.low + ticks))
    end;
    repaint t
  in
  (* Arrows move the pinned order a tick, or a hundredth of the window. *)
  let nudge seconds ticks =
    Option.iter (fun (time, price) ->
        let into lo hi x = Float.max lo (Float.min hi x) in
        let time = if seconds = 0. then time else into v.x0 (Float.min v.x1 (latest t)) (time +. seconds) in
        let price = if ticks = 0 then price else Int.max t.low (Int.min (t.low + t.rows - 1) (price + ticks)) in
        t.pin <- Some (time, price))
      t.pin;
    changed t
  in
  let choose () =
    if M.length t.map > 0 then begin
      t.pin <-
        (match t.pin with
         | Some _ -> None
         | None ->
             match Option.bind t.pointer (pick t) with
             | Some _ as under_pointer -> under_pointer
             | None ->
                 let time = centre t (columns t / 2) in
                 let i = M.at t.map time in
                 let bid = if i < 0 then min_int else M.bid t.map i in
                 Some (time, if bid < t.low || bid >= t.low + t.rows then t.low + (t.rows / 2) else bid));
      changed t
    end
  in
  let arrow e x y =
    prevent e;
    if Option.is_some t.pin then nudge (float x *. View.span_x v *. 0.01) y
    else pan (float x *. View.span_x v *. 0.1) (2 * y)
  in
  let key e =
    let middle = t.plot.width *. 0.5 in
    match Jsx.to_string (Jsx.get e "key") with
    | "Enter" -> prevent e; choose ()
    | "Home" -> prevent e; reset ()
    | "Escape" -> t.pin <- None; t.pointer <- None; changed t
    | "ArrowLeft" -> arrow e (-1) 0
    | "ArrowRight" -> arrow e 1 0
    | "ArrowDown" -> arrow e 0 (-1)
    | "ArrowUp" -> arrow e 0 1
    | "+" | "=" -> prevent e; zoom middle 0.7
    | "-" -> prevent e; zoom middle (1. /. 0.7)
    | _ -> ()
  in
  (* One pointer drags at a time: its id and where it was. *)
  let drag = ref None and moved = ref false in
  let id e = Jsx.to_int (Jsx.get e "pointerId") in
  let down e =
    if Option.is_none !drag && Jsx.to_int (Jsx.get e "button") = 0 then begin
      let x, y = pos e in
      moved := false;
      drag := Some (id e, x, y);
      ignore (Jsx.meth root "setPointerCapture" [| Jsx.get e "pointerId" |])
    end
  in
  let release e = match !drag with Some (held, _, _) when held = id e -> drag := None | _ -> () in
  let leave e = release e; t.pointer <- None; changed t in
  let move e =
    let x, y = pos e in
    match !drag with
    | None -> t.pointer <- Some (x, y); changed t
    | Some (held, _, _) when held <> id e -> ()
    | Some (held, a, b) ->
        t.pointer <- Some (x, y);
        if !moved || Float.abs (x -. a) +. Float.abs (y -. b) > 4. *. dpr t then begin
          moved := true;
          let row = t.plot.height /. float t.rows in
          let ticks = int_of_float ((y -. b) /. row) in
          pan ((a -. x) *. View.span_x v /. t.plot.width) ticks;
          drag := Some (held, x, b +. float ticks *. row)
        end
  in
  let click e =
    if not !moved then begin
      t.pointer <- Some (pos e);
      t.pin <- (match t.pin with Some _ -> None | None -> pick t (pos e));
      changed t
    end
  in
  let wheel e =
    prevent e;
    let _, dy = Pointer.wheel_delta e ~page:(Surface.height t.surface) in
    let x = Float.max 0. (Float.min t.plot.width (fst (pos e))) in
    zoom x (exp (Float.max (-0.5) (Float.min 0.5 (dy *. 0.002))))
  in
  Jsx.style root "cursor" "crosshair";
  Jsx.style root "outlineOffset" "-2px";
  let label = "Hypothetical fills by time and price. Arrows pan, plus and minus zoom, Home follows live. Enter or a click picks an order, then arrows move it and Escape lets go." in
  ignore (Jsx.meth root "setAttribute" [| Jsx.str "role"; Jsx.str "application" |]);
  ignore (Jsx.meth root "setAttribute" [| Jsx.str "aria-label"; Jsx.str label |]);
  [ on "focus" (fun _ -> Jsx.style root "outline" ("2px solid " ^ Theme.css t.theme.line));
    on "blur" (fun _ -> Jsx.style root "outline" "none");
    on "pointerdown" down; on "pointermove" move;
    on "pointerup" release; on "lostpointercapture" release;
    on "pointercancel" leave; on "pointerleave" (fun _ -> t.pointer <- None; changed t);
    on "click" click; on "dblclick" (fun _ -> reset ());
    on "wheel" wheel; on "keydown" key ]

(* On the page for screen readers, but not on the screen. *)
let live_region root =
  let el = Jsx.el "div" in
  List.iter (fun (k, v) -> Jsx.style el k v)
    [ "position", "absolute"; "width", "1px"; "height", "1px"; "overflow", "hidden"; "clipPath", "inset(50%)" ];
  ignore (Jsx.meth el "setAttribute" [| Jsx.str "role"; Jsx.str "status" |]);
  Jsx.append_child root el;
  el

let create ?(theme = Theme.dark) ?(mode = M.Outcome) ?(format = string_of_int) ~parent map =
  let surface = Surface.create ~parent 2 in
  let layer i = C.get (Surface.layer surface i) in
  let t = {
    map; surface; base = layer 0; overlay = layer 1; frame = Frame.create (); image = Jsx.el "canvas";
    status = live_region (Surface.root surface);
    view = View.create (); plot = View.rect (); cache = C.measure_cache (); format;
    theme; paint = Paint.make theme 1.; mode; colours = colours theme mode; codes = [||]; data = Jsx.null; pixels = Jsx.null; events = [||];
    low = -12; rows = 24; following = true; auto_price = true; drawn = -1; horizon = nan;
    pointer = None; pin = None; said = ""; detach = []
  } in
  let layout () = Frame.invalidate t.frame resize in
  Frame.set_draw t.frame (draw t);
  Surface.on_resize surface layout;
  t.detach <- listen t;
  layout ();
  t

let destroy t =
  Frame.cancel t.frame;
  List.iter (fun f -> f ()) t.detach;
  t.detach <- [];
  Surface.destroy t.surface
