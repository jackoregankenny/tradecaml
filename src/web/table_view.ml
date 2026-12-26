open Canvas

type align = Left | Centre | Right

(* Measure the common case without building a closure. Clip even fitted
   text: ink (particularly fallback glyphs) can overhang the advance. *)
let cell cache c (p : Paint.t) ~font:slot ~colour align ~pad x y w h s =
  let width = w -. 2. *. pad in
  if width > 0. && String.length s > 0 then begin
    save c;
    begin_path c;
    rect c x y w h;
    clip c;
    let text =
      if measure cache c ~font:slot s <= width then s
      else Ui.Grid.shorten ~measure:(measure cache c ~font:slot) ~width s
    in
    let at = match align with
      | Left -> text_align c p.left; x +. pad
      | Right -> text_align c p.right; x +. w -. pad
      | Centre -> text_align c p.center; x +. w *. 0.5
    in
    fill_style c colour;
    if String.length text > 0 then
      fill_text c text at (y +. h *. 0.5);
    restore c
  end

open Tradecaml
open Table
module D = Datatable
module Grid = Ui.Grid

(* Text and flash deadlines belong to screen slots. A different entry
   passing through the same slot must never inherit the previous flash. *)
type row = {
  stamp : Grid.stamp;
  mutable entry : int;
  mutable version : int;
  mutable expires : float;
  texts : string array;
  until : float array;
}

let blank = max_int

let row n =
  { stamp = Grid.stamp (); entry = blank; version = 0; expires = infinity;
    texts = Array.make n ""; until = Array.make n 0. }

type drag = Idle | Resize of int * float * int | Move of int * float

type t = {
  layer : Canvas.layer;
  frame : Frame.t;
  cache : Canvas.measure;
  data : D.t;
  columns : Schema.column array;
  layout : Layout.t;
  selection : Selection.t;
  totals : bool;
  flash : bool;
  align : align array;
  colour : Paint.t -> int -> int -> Jsx.t;
  mutable theme : Theme.t;
  mutable paint : Paint.t;
  mutable follow : bool;
  mutable height : float;
  mutable display : int array;
  mutable edges : float array;
  mutable offset : float;
  mutable entries : int array;
  mutable slots : row array;
  mutable epoch : int;
  mutable sort : (int * Schema.dir) list;
  mutable focused : bool;
  mutable header : int;
  mutable drag : drag;
  mutable dragged : bool;
  mutable detach : (unit -> unit) list;
}

let layout t = t.layout
let selection t = t.selection
let model = 8
let changed t = Frame.invalidate t.frame model
let resize = 1
let full = 2
let header = 4
let pan = 16
let request_layout t = Frame.invalidate t.frame resize
let set_theme t theme = t.theme <- theme; Frame.invalidate t.frame full

let set_follow t follow =
  t.follow <- follow;
  D.set_follow t.data follow;
  changed t

let set_top t top =
  let height = Array.length t.entries in
  let top = Int.min (Int.max 0 (D.rows t.data - height)) (Int.max 0 top) in
  D.set_viewport t.data ~top ~height;
  t.follow <- false;
  changed t

let paint theme dpr = Paint.make { theme with Theme.font = "ui-monospace, Menlo, Consolas, monospace" } dpr
let unit_width t = 8. *. Surface.dpr t.layer.surface
let width t = Surface.px_width t.layer.surface
let limit t = Float.max 0. (t.edges.(Array.length t.display) -. width t)

let fit t =
  ignore (Surface.layout t.layer.surface);
  t.height <- Float.round (21. *. Surface.dpr t.layer.surface);
  let height = Grid.rows ~height:t.height ~totals:t.totals (Surface.px_height t.layer.surface) in
  t.entries <- Array.make height blank;
  t.slots <- Array.init (height + Bool.to_int t.totals) (fun _ -> row (Array.length t.columns));
  D.set_viewport t.data ~top:(D.top t.data) ~height;
  D.set_follow t.data t.follow

let columns_changed t =
  let display = Layout.display t.layout in
  let edges = Grid.edges ~scale:(unit_width t) ~width:(Layout.width t.layout) display in
  let rec same i =
    i = Array.length display ||
    (display.(i) = t.display.(i) && edges.(i + 1) = t.edges.(i + 1) && same (i + 1))
  in
  if Array.length display = Array.length t.display && same 0 then false
  else begin
    t.display <- display;
    t.edges <- edges;
    t.header <- Int.min t.header (Array.length display - 1);
    true
  end

let fill t colour x y w h =
  Canvas.fill_style t.layer.ctx colour;
  Canvas.fill_rect t.layer.ctx x y w h

let label t j =
  let col = t.display.(j) in
  let rec suffix n = function
    | [] -> ""
    | (c, dir) :: rest ->
        if c <> col then suffix (n + 1) rest
        else (match dir with Schema.Asc -> " ↑" | Desc -> " ↓") ^ string_of_int n
  in
  t.columns.(col).name ^ suffix 1 t.sort

let heading t =
  let p = t.paint and h = t.height and font = Paint.f_axis_bold in
  fill t p.bg 0. 0. (width t) h;
  fill t p.grid_strong 0. 0. (width t) h;
  Canvas.font t.layer.ctx p.fonts.(font);
  Canvas.text_baseline t.layer.ctx p.middle;
  for j = 0 to Array.length t.display - 1 do
    let x = t.edges.(j) -. t.offset and w = t.edges.(j + 1) -. t.edges.(j) in
    if x < width t && x +. w > 0. then begin
      cell t.cache t.layer.ctx p ~font ~colour:p.text_strong t.align.(t.display.(j))
        ~pad:(6. *. Surface.dpr t.layer.surface) x 0. w h (label t j);
      fill t p.border (x +. w -. 1.) 0. 1. h;
      if t.focused && j = t.header then fill t p.line x (h -. 2.) w 2.
    end
  done

let update_text t r ts entry version =
  let same = entry = r.entry in
  if not same || version <> r.version then begin
    for j = 0 to Array.length t.display - 1 do
      let col = t.display.(j) in
      let s = D.cell_text t.data entry col in
      if not same then r.until.(col) <- 0.
      else if t.flash && entry >= 0 && not (String.equal s r.texts.(col)) then
        r.until.(col) <- ts +. 300.;
      r.texts.(col) <- s
    done;
    r.entry <- entry;
    r.version <- version
  end

let decorate t entry j s =
  if j <> 0 || entry >= 0 then s
  else if entry = -1 then (if String.equal s "" then "Total" else "Σ " ^ s)
  else
    let group = -1 - entry in
    let arrow = if D.collapsed t.data group then "▸ " else "▾ " in
    String.make (2 * (D.group_level t.data group - 1)) ' ' ^ arrow ^ s

let body t r ts i selected =
  let entry = r.entry and p = t.paint and h = t.height in
  let y = float_of_int (i + 1) *. h in
  let font = if entry < 0 then Paint.f_axis_bold else Paint.f_axis in
  if entry < 0 then fill t p.grid_strong 0. y (width t) h;
  if selected then begin
    Canvas.global_alpha t.layer.ctx 0.18;
    fill t p.line 0. y (width t) h;
    Canvas.global_alpha t.layer.ctx 1.;
    fill t p.line 0. y 2. h
  end;
  Canvas.font t.layer.ctx p.fonts.(font);
  Canvas.text_baseline t.layer.ctx p.middle;
  for j = 0 to Array.length t.display - 1 do
    let col = t.display.(j) in
    let x = t.edges.(j) -. t.offset and w = t.edges.(j + 1) -. t.edges.(j) in
    if x < width t && x +. w > 0. then begin
      if r.until.(col) > ts then begin
        r.expires <- Float.min r.expires r.until.(col);
        Canvas.global_alpha t.layer.ctx 0.23;
        fill t p.line x y w h;
        Canvas.global_alpha t.layer.ctx 1.
      end;
      let text = decorate t entry j r.texts.(col) in
      cell t.cache t.layer.ctx p ~font ~colour:(t.colour p entry col) t.align.(col)
        ~pad:(6. *. Surface.dpr t.layer.surface) x y w h text
    end
  done;
  fill t p.grid 0. (y +. h -. 1.) (width t) 1.

(* Selection.mem is polymorphic internally. These spans are whole rows,
   so we only have to test the vertical bounds. *)
let rec selected_row (i : int) = function
  | [] -> false
  | (a, b, _, _) :: rest -> (i >= a && i <= b) || selected_row i rest

let repaint t ts all regroup =
  let top = D.top t.data in
  let count = D.window t.data ~top t.entries in
  let spans = Selection.spans t.selection t.data t.layout in
  let animate = ref false in
  for i = 0 to Array.length t.slots - 1 do
    let r = t.slots.(i) in
    let entry = if i < count then t.entries.(i) else if i = Array.length t.entries then -1 else blank in
    let version = if entry = blank then 0 else D.version_of t.data entry in
    let selected = i < count && selected_row (top + i) spans in
    let changed = Grid.update r.stamp ~entry ~version ~flags:(Bool.to_int selected) in
    if changed || all || ts >= r.expires || (regroup && entry < 0) then begin
      fill t t.paint.bg 0. (float_of_int (i + 1) *. t.height) (width t) t.height;
      r.expires <- infinity;
      if entry = blank then r.entry <- blank
      else begin
        if regroup && entry < 0 then r.entry <- blank;
        update_text t r ts entry version;
        body t r ts i selected
      end
    end;
    if r.expires < infinity then animate := true
  done;
  !animate

let same_key (a, x) (b, y) =
  Int.equal a b && match x, y with Schema.Asc, Schema.Asc | Desc, Desc -> true | _ -> false

let draw t ts dirty =
  let resized = dirty land resize <> 0 in
  if resized then fit t;
  let inspect = resized || dirty land model <> 0 in
  let columns = inspect && columns_changed t in
  if columns then Array.iter (fun r -> r.entry <- blank) t.slots;
  let all = columns || dirty land (resize lor full lor pan) <> 0 in
  if all then begin
    t.offset <- Float.min t.offset (limit t);
    if resized || dirty land full <> 0 then begin
      t.paint <- paint t.theme (Surface.dpr t.layer.surface);
      Canvas.clear_measures t.cache
    end;
    fill t t.paint.bg 0. 0. (width t) (Surface.px_height t.layer.surface)
  end;
  if all || dirty land header <> 0 then
    Jsx.style (Surface.root t.layer.surface) "outline"
      (if t.focused then "2px solid " ^ Theme.css t.theme.line else "none");
  let sort = if inspect then (D.view t.data).sort else t.sort in
  if all || dirty land header <> 0 || not (List.equal same_key sort t.sort) then begin
    t.sort <- sort;
    heading t
  end;
  let epoch = D.group_epoch t.data in
  let regroup = epoch <> t.epoch in
  t.epoch <- epoch;
  repaint t ts all regroup

let sort_by t col add =
  let keys = (D.view t.data).sort in
  let rec toggle = function
    | [] -> [col, Schema.Asc]
    | (c, dir) :: rest when c = col ->
        (c, (match dir with Schema.Asc -> Schema.Desc | Desc -> Asc)) :: rest
    | key :: rest -> key :: toggle rest
  in
  D.set_sort t.data (toggle (if add then keys else List.filter (fun (c, _) -> c = col) keys));
  changed t

(* Layout.move targets the full order, including hidden columns. *)
let move t col target =
  Array.iteri (fun i c -> if c = target then Layout.move t.layout ~col ~to_:i) (Layout.order t.layout);
  changed t

let select t i =
  Selection.clear t.selection;
  Selection.select_rows t.selection t.data i i;
  Selection.set_current t.selection t.data i;
  let top = D.top t.data and height = Array.length t.entries in
  if i < top then set_top t i else if i - top >= height then set_top t (i - height + 1);
  changed t

let toggle_group t entry =
  let g = -1 - entry in
  D.set_collapsed t.data g (not (D.collapsed t.data g));
  changed t

let scroll_x t x =
  let x = Float.round (Float.max 0. (Float.min (limit t) x)) in
  if x <> t.offset then (t.offset <- x; Frame.invalidate t.frame pan)

let position t e =
  (* Canvas and capture root have the same origin. Offsets avoid a
     layout read on every pointermove during a live column resize. *)
  let dpr = Surface.dpr t.layer.surface in
  Jsx.fl e "offsetX" *. dpr +. t.offset, Jsx.fl e "offsetY" *. dpr

let flag e k = Jsx.to_bool (Jsx.get e k)
let prevent e = ignore (Jsx.meth e "preventDefault" [||])

let down t e =
  let x, y = position t e in
  let j = Grid.column t.edges x in
  t.dragged <- false;
  if Jsx.to_int (Jsx.get e "button") = 0 && j >= 0 && y < t.height then begin
    let col = t.display.(j) in
    t.drag <- (if t.edges.(j + 1) -. x <= 5. *. Surface.dpr t.layer.surface
               then Resize (col, x, Layout.width t.layout col) else Move (col, x));
    ignore (Jsx.meth (Surface.root t.layer.surface) "setPointerCapture" [| Jsx.get e "pointerId" |])
  end

let motion t e =
  let x, y = position t e in
  match t.drag with
  | Resize (col, start, w) ->
      Layout.set_width t.layout ~col (Int.max 4 (w + int_of_float (Float.round ((x -. start) /. unit_width t))));
      changed t
  | _ ->
      let j = Grid.column t.edges x in
      let edge = j >= 0 && y < t.height && t.edges.(j + 1) -. x <= 5. *. Surface.dpr t.layer.surface in
      Jsx.style (Surface.root t.layer.surface) "cursor" (if edge then "col-resize" else "default")

let up t e =
  let x, y = position t e in
  let j = Grid.column t.edges x in
  let drag = t.drag in
  t.drag <- Idle;
  match drag with
  | Move (col, start) ->
      t.dragged <- Float.abs (x -. start) >= 4. *. Surface.dpr t.layer.surface || y >= t.height;
      if j >= 0 && y >= 0. && y < t.height && t.display.(j) <> col then begin
        t.dragged <- true;
        move t col t.display.(j)
      end
  | Resize _ -> t.dragged <- true
  | Idle -> ()

let click t e =
  let x, y = position t e in
  let i = Grid.slot ~height:t.height ~rows:(Array.length t.entries) y in
  if t.dragged then t.dragged <- false
  else if y >= 0. && y < t.height then begin
    let j = Grid.column t.edges x in
    if j >= 0 then sort_by t t.display.(j) (flag e "shiftKey")
  end else if i >= 0 then begin
    let entry = t.slots.(i).entry in
    if entry <> blank && (entry >= 0 || t.epoch = D.group_epoch t.data) then begin
      let pos = D.find t.data entry in
      if pos >= 0 then begin
        if t.header >= 0 then (t.header <- -1; Frame.invalidate t.frame header);
        select t pos;
        if entry < 0 then toggle_group t entry
      end
    end
  end

let focus_header t j =
  t.header <- j;
  if j >= 0 then begin
    if t.edges.(j) < t.offset then scroll_x t t.edges.(j)
    else if t.edges.(j + 1) > t.offset +. width t then scroll_x t (t.edges.(j + 1) -. width t)
  end;
  Frame.invalidate t.frame header

let key t e =
  let current = Selection.current t.selection t.data and n = D.rows t.data in
  let j = t.header and last = Array.length t.display - 1 in
  let choose i =
    if n > 0 then begin
      if j >= 0 then focus_header t (-1);
      select t (Int.max 0 (Int.min (n - 1) i))
    end
  in
  let horizontal d =
    let k = Int.min last (Int.max 0 (j + d)) in
    if j >= 0 && flag e "altKey" then begin
      let col = t.display.(j) in
      if flag e "shiftKey" then (move t col t.display.(k); focus_header t k)
      else (Layout.set_width t.layout ~col (Int.max 4 (Layout.width t.layout col + d)); changed t)
    end else focus_header t k
  in
  let handled = match Jsx.to_string (Jsx.get e "key") with
    | "ArrowLeft" -> horizontal (-1); true
    | "ArrowRight" -> horizontal 1; true
    | "ArrowUp" when current = 0 || j >= 0 -> focus_header t (Int.min last (Int.max 0 j)); true
    | "ArrowUp" -> choose (if current < 0 then D.top t.data else current - 1); true
    | "ArrowDown" -> choose (if current < 0 || j >= 0 then D.top t.data else current + 1); true
    | "Home" -> choose 0; true
    | "End" -> choose (n - 1); true
    | "PageUp" -> choose (current - Array.length t.entries); true
    | "PageDown" -> choose (current + Array.length t.entries); true
    | "Enter" | " " when j >= 0 -> sort_by t t.display.(j) (flag e "shiftKey"); true
    | "Enter" | " " when current >= 0 -> toggle_group t (D.row t.data current); true
    | _ -> false
  in
  if handled then prevent e

let listen t =
  let root = Surface.root t.layer.surface and remainder = ref 0. in
  let on name f =
    let k = "on" ^ name in
    Jsx.set root k (Jsx.fn1 f);
    fun () -> Jsx.set root k Jsx.null
  in
  let wheel e =
    (* A line is one row, a page excludes the frozen header and totals. *)
    let scale = match Jsx.to_int (Jsx.get e "deltaMode") with
      | 1 -> 21.
      | 2 -> 21. *. float_of_int (Array.length t.entries)
      | _ -> 1.
    in
    let dx = Jsx.fl e "deltaX" *. scale and dy = Jsx.fl e "deltaY" *. scale in
    let dx, dy = if flag e "shiftKey" && dx = 0. then dy, 0. else dx, dy in
    if dx <> 0. then scroll_x t (t.offset +. dx *. Surface.dpr t.layer.surface);
    remainder := !remainder +. dy;
    let rows = int_of_float (!remainder /. 21.) in
    if rows <> 0 then begin
      remainder := !remainder -. float_of_int rows *. 21.;
      set_top t (D.top t.data + rows)
    end;
    prevent e
  in
  Jsx.style root "outlineOffset" "-2px";
  ignore (Jsx.meth root "setAttribute" [| Jsx.str "aria-label"; Jsx.str "Data table" |]);
  [ on "focus" (fun _ -> t.focused <- true; Frame.invalidate t.frame header);
    on "blur" (fun _ -> t.focused <- false; focus_header t (-1));
    on "pointerdown" (down t); on "pointermove" (motion t); on "pointerup" (up t);
    on "pointercancel" (fun _ -> t.drag <- Idle);
    on "click" (click t); on "wheel" wheel; on "keydown" (key t) ]

let create ?(theme = Theme.dark) ?layout ?(totals = false) ?(follow = false) ?(flash = false)
    ?align ?(cell_colour = fun (p : Paint.t) _ _ -> p.text_strong) ~parent data =
  let columns = D.columns data in
  let layout = match layout with
    | Some l when Array.length (Layout.order l) <> Array.length columns -> invalid_arg "Table_view.create: layout"
    | Some l -> l
    | None -> Layout.create columns
  in
  let align = Array.mapi (fun i col ->
      match align with Some f -> f i | None -> if Schema.is_num col then Right else Left) columns in
  let surface = Surface.create ~parent 1 in
  let layer = Canvas.{surface; ctx = get (Surface.layer surface 0)} in
  let t =
    { layer; frame = Frame.create (); cache = Canvas.measure_cache ();
      data; columns; layout; selection = Selection.create (); totals; flash; align; colour = cell_colour;
      theme; paint = paint theme 1.; follow; height = 21.; display = [||]; edges = [|0.|]; offset = 0.;
      entries = [||]; slots = [||]; epoch = 0; sort = []; focused = false; header = -1;
      drag = Idle; dragged = false; detach = [] }
  in
  Frame.set_draw t.frame (draw t);
  Surface.on_resize surface (fun () -> request_layout t);
  t.detach <- listen t;
  request_layout t;
  t

let destroy t =
  Frame.cancel t.frame;
  List.iter (fun f -> f ()) t.detach;
  t.detach <- [];
  Surface.destroy t.layer.surface
