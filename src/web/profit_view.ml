open Tradecaml
module Curve = Profit.Curve
module Plot = Profit_plot

(* Selections and gesture anchors are rows, never pixels. An empty plot
   has lo = 0, hi = -1. Only a window ending at the previous newest row
   moves on append, and only the whole window grows. *)
type t = {
  plot : Plot.t;
  frame : Frame.t;
  mutable theme : Theme.t;
  mutable length : int;
  mutable origin : float;
  mutable span : float;
  mutable left : int;
  mutable right : int;
  mutable cursor : int;
  mutable anchor : int;
  mutable dragging : bool;
  mutable keyboard : bool;
  mutable on_select : unit -> unit;
  mutable detach : (unit -> unit) list;
}

let repaint t = Frame.invalidate t.frame 1
let first t = if t.left >= 0 then t.left else if t.plot.hi < 0 then -1 else t.plot.lo
let last t = if t.left >= 0 then t.right else t.plot.hi
let set_on_select t f = t.on_select <- f
let clamp lo hi i = Int.max lo (Int.min hi i)

(* Keep fractional rows between wheel events. When zoomed in, many
   small trackpad movements may add up to a single row. *)
let sync t =
  t.origin <- float t.plot.lo;
  t.span <- float (t.plot.hi - t.plot.lo)

let cursor t i keyboard =
  if i < 0 then t.anchor <- -1;
  if t.cursor <> i || t.keyboard <> keyboard then begin
    t.cursor <- i; t.keyboard <- keyboard;
    Frame.request t.frame
  end

(* The cursor stays on its row, and goes when that row leaves the view. *)
let window t lo hi =
  let p = t.plot in
  if lo <> p.lo || hi <> p.hi then begin
    p.lo <- lo; p.hi <- hi;
    if t.cursor < lo || t.cursor > hi then cursor t (-1) false;
    repaint t
  end;
  sync t

let changed t =
  let p = t.plot in
  let n = Curve.length p.curve in
  let more = n - t.length in
  if more > 0 then begin
    let newest = p.hi = t.length - 1 in
    t.length <- n;
    if newest then window t (if p.lo > 0 then p.lo + more else 0) (n - 1)
  end

let pick t left right =
  if t.left <> left || t.right <> right then begin
    t.left <- left; t.right <- right;
    repaint t;
    true
  end else false

let select t ~first ~last =
  if first < 0 || last < first || last >= Curve.length t.plot.curve then invalid_arg "Profit_view.select";
  changed t;
  t.anchor <- -1;
  ignore (pick t first last)

let clear t =
  t.anchor <- -1;
  ignore (pick t (-1) (-1))

let show_all t =
  changed t;
  window t 0 (t.length - 1)

let show t ~from ~until =
  if not (Float.is_finite from && Float.is_finite until && from <= until) then invalid_arg "Profit_view.show";
  changed t;
  if t.length > 0 then begin
    let row time = Curve.row_at t.plot.curve ~time in
    let hi = Int.max 0 (row until) in
    window t (Int.min hi (row (Float.pred from) + 1)) hi
  end

let set_theme t theme =
  t.theme <- theme;
  Plot.restyle t.plot theme;
  repaint t

let draw t _ dirty =
  let first = first t and last = last t in
  if dirty land 1 <> 0 then Plot.draw t.plot t.theme ~first ~last ~selected:(t.left >= 0);
  Plot.inspect t.plot ~first ~last ~cursor:t.cursor ~keyboard:t.keyboard ~dragging:t.dragging;
  false

let navigate t ~at ~scale ~shift =
  if t.length > 1 then begin
    let limit = float (t.length - 1) in
    let span = Float.max 1. (Float.min limit (Float.max 1. t.span *. scale)) in
    let start = t.origin +. at *. (t.span -. span) +. shift *. span in
    let origin = Float.max 0. (Float.min (limit -. span) start) in
    let width = int_of_float (Float.round span) in
    let lo = Int.min (t.length - 1 - width) (int_of_float (Float.round origin)) in
    window t lo (lo + width);
    t.origin <- origin;
    t.span <- span
  end

type gesture = New | Resize of int | Move of int * int

type drag =
  | Idle
  | Held of int * float * int * gesture
  | Pinch of int * float * int * float

let listen t =
  let p = t.plot in
  let root = Surface.root p.surface in
  let fraction x =
    let offset = x *. Plot.dpr p -. Plot.left p -. 0.5 in
    Float.max 0. (Float.min 1. (offset /. Float.max 1. (Plot.span p -. 1.)))
  in
  let row x = p.lo + int_of_float (Float.round (fraction x *. float (p.hi - p.lo))) in
  let inside x y =
    let d = Plot.dpr p in
    p.hi >= 0 && x *. d >= Plot.left p -. 5. *. d && x *. d <= Plot.right p +. 5. *. d
    && y *. d >= Plot.top p -. 6. *. d && y *. d <= Plot.bottom p +. 6. *. d
  in
  let choose a b =
    if pick t (Int.min a b) (Int.max a b) then t.on_select ()
  in
  let gesture x =
    if t.left < 0 || t.left > p.hi || t.right < p.lo then New
    else
      let a = Plot.x p t.left /. Plot.dpr p and b = Plot.x p t.right /. Plot.dpr p in
      let radius = Float.max 3. (Float.min 8. ((b -. a) *. 0.3)) in
      if t.left >= p.lo && Float.abs (x -. a) <= radius then Resize t.right
      else if t.right <= p.hi && Float.abs (x -. b) <= radius then Resize t.left
      else if x > a && x < b then Move (t.left, t.right)
      else New
  in
  let drag = ref Idle and moved = ref false and position = ref 0. in
  let id e = Jsx.to_int (Jsx.get e "pointerId") in
  let capture e = ignore (Jsx.meth root "setPointerCapture" [| Jsx.get e "pointerId" |]) in
  let down e =
    let x,y = Pointer.pos root e in
    if inside x y && Jsx.to_int (Jsx.get e "button") = 0 then
      match !drag with
      | Idle ->
          moved := false; position := x; t.anchor <- -1;
          drag := Held (id e, x, row x, gesture x);
          capture e
      | Held (held, _, _, _) when held <> id e ->
          moved := true;
          drag := Pinch (held, !position, id e, x);
          capture e
      | _ -> ()
  in
  let move e =
    let x,y = Pointer.pos root e in
    let i = row x in
    match !drag with
    | Idle ->
        let over = inside x y in
        let shape = if not over then "default" else match gesture x with
          | New -> "crosshair" | Resize _ -> "ew-resize" | Move _ -> "grab"
        in
        Jsx.style root "cursor" shape;
        if t.keyboard then t.anchor <- -1;
        cursor t (if over then i else -1) false
    | Held (held, start, from, action) when held = id e ->
        position := x;
        if !moved || Float.abs (x -. start) >= 3. then begin
          moved := true; t.dragging <- true;
          cursor t i false;
          match action with
          | New -> choose from i
          | Resize anchor -> choose anchor i
          | Move (lo, hi) ->
              let delta = clamp (-lo) (t.length - 1 - hi) (i - from) in
              choose (lo + delta) (hi + delta)
        end
    | Pinch (a, u, b, v) when id e = a || id e = b ->
        let l,r = if id e = a then x,v else u,x in
        let at = fraction ((u +. v) *. 0.5) in
        let separation l r = Float.max 5. (Float.abs (l -. r)) in
        navigate t ~at ~scale:(separation u v /. separation l r) ~shift:(at -. fraction ((l +. r) *. 0.5));
        cursor t (-1) false;
        drag := Pinch (a, l, b, r)
    | _ -> ()
  in
  let stop () =
    drag := Idle;
    if t.dragging then (t.dragging <- false; Frame.request t.frame)
  in
  let release e =
    match !drag with
    | Held (a, _, _, _) when a = id e -> stop ()
    | Pinch (a, _, b, _) when a = id e || b = id e -> stop ()
    | _ -> ()
  in
  let click e =
    let x,y = Pointer.pos root e in
    if not !moved && inside x y then (t.anchor <- -1; choose (-1) (-1));
    moved := false
  in
  let prevent e = ignore (Jsx.meth e "preventDefault" [||]) in
  let wheel e =
    let x,y = Pointer.pos root e in
    if inside x y then begin
      prevent e;
      let dx,dy = Pointer.wheel_delta e ~page:(Surface.height p.surface) in
      if Float.abs dx > Float.abs dy then navigate t ~at:0. ~scale:1. ~shift:(dx *. Plot.dpr p /. Plot.span p)
      else navigate t ~at:(fraction x) ~scale:(exp (dy *. 0.002)) ~shift:0.;
      cursor t (row x) false
    end
  in
  let key e =
    let current = if t.cursor < 0 then p.lo else t.cursor in
    let extend = Jsx.to_bool (Jsx.get e "shiftKey") in
    let jump start i =
      prevent e;
      let span = p.hi - p.lo in
      cursor t i true;
      if i < p.lo then window t i (i + span) else if i > p.hi then window t (i - span) i;
      if extend then begin
        if t.anchor < 0 then t.anchor <- start;
        choose t.anchor i
      end else t.anchor <- i
    in
    let arrow right =
      let step = Int.max 1 (int_of_float (Float.round (float (Plot.rows p) *. Plot.dpr p /. Plot.span p))) in
      let start =
        if extend && t.left >= 0 && (not t.keyboard || t.anchor < 0) then begin
          t.anchor <- (if right then t.left else t.right);
          if right then t.right else t.left
        end else current
      in
      jump start (if right then start + Int.min step (t.length - 1 - start) else Int.max 0 (start - step))
    in
    let zoom scale =
      prevent e;
      sync t;
      let at = if t.cursor < 0 || p.hi = p.lo then 0.5 else float (current - p.lo) /. float (p.hi - p.lo) in
      navigate t ~at ~scale ~shift:0.
    in
    if t.length > 0 then
      match Jsx.to_string (Jsx.get e "key") with
      | "ArrowLeft" -> arrow false
      | "ArrowRight" -> arrow true
      | "Home" -> jump current 0
      | "End" -> jump current (t.length - 1)
      | "+" | "=" -> zoom 0.6
      | "-" -> zoom (1. /. 0.6)
      | "Escape" -> prevent e; stop (); moved := true; t.anchor <- -1; choose (-1) (-1)
      | _ -> ()
  in
  let on name f =
    let k = "on" ^ name in
    Jsx.set root k (Jsx.fn1 f);
    fun () -> Jsx.set root k Jsx.null
  in
  [ on "pointerdown" down; on "pointermove" move;
    on "pointerup" release; on "lostpointercapture" release;
    on "pointercancel" (fun e -> release e; cursor t (-1) false);
    on "pointerleave" (fun _ -> if not t.keyboard then cursor t (-1) false);
    on "click" click; on "dblclick" (fun _ -> choose (-1) (-1));
    on "focus" (fun _ -> Jsx.style root "outline" ("2px solid " ^ Theme.css t.theme.line));
    on "blur" (fun _ -> Jsx.style root "outline" "none"; cursor t (-1) false);
    on "wheel" wheel; on "keydown" key ]

(* Text.number leaves four digits ungrouped. Keep the comma for money. *)
let money v =
  let s = Text.number ~decimals:0 v in
  let start = if v < 0. then 1 else 0 in
  if String.length s - start = 4 then String.sub s 0 (start + 1) ^ "," ^ String.sub s (start + 1) 3
  else s

let create ?(theme = Theme.dark) ?(format = money) ?names ~parent curve =
  let names = match names with
    | None -> [||]
    | Some a when Array.length a = Curve.parts curve -> a
    | Some _ -> invalid_arg "Profit_view.create"
  in
  let surface = Surface.create ~parent 2 in
  let root = Surface.root surface in
  Plot_dom.attr root "role" "application";
  Plot_dom.attr root "aria-label"
    "Profit over time. Left and right inspect. Shift extends. Plus and minus zoom. Home and End jump. Escape clears.";
  let plot = Plot.create surface theme curve format names in
  let t = { plot; frame = Frame.create (); theme; length = Curve.length curve; origin = 0.; span = float plot.hi;
            left = -1; right = -1;
            cursor = -1; anchor = -1; dragging = false; keyboard = false; on_select = ignore; detach = [] } in
  Frame.set_draw t.frame (draw t);
  t.detach <- listen t;
  let layout () =
    ignore (Surface.layout surface);
    set_theme t t.theme
  in
  Surface.on_resize surface layout;
  layout ();
  t

let destroy t =
  Frame.cancel t.frame;
  List.iter (fun detach -> detach ()) t.detach;
  t.detach <- []; t.on_select <- ignore;
  Surface.destroy t.plot.surface
