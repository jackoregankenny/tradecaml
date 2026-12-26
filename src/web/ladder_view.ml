open Tradecaml
open Ui.Grid

type t = {
  layer : Canvas.layer;
  frame : Frame.t;
  ladder : Ladder.t;
  fields : field array;
  cache : Canvas.measure;
  on_click : Depth.side -> int -> unit;
  mutable theme : Theme.t;
  mutable paint : Paint.t;
  mutable edges : float array;
  mutable height : float;
  mutable stamps : stamp array;
  mutable prices : int array;
  mutable values : int array array;
  mutable labels : string array array;
  mutable maximum : int;
  mutable hover : int;
  mutable cursor : int;
  mutable side : Depth.side;
  mutable focused : bool;
  mutable detach : (unit -> unit) list;
}

let changed t = Frame.request t.frame
let resize = 1
let restyle = 2
let focus = 4
let request_layout t = Frame.invalidate t.frame resize
let set_theme t theme = t.theme <- theme; Frame.invalidate t.frame restyle

(* Monospaced digits even where canvas ignores font-variant-numeric. *)
let paint theme dpr = Paint.make { theme with Theme.font = "ui-monospace, Menlo, Consolas, monospace" } dpr

let layout t =
  let s = t.layer.surface in
  ignore (Surface.layout s);
  t.height <- Float.round (21. *. Surface.dpr s);
  t.edges <- fit ~width:(Surface.px_width s) t.fields;
  let available = rows ~height:t.height ~totals:false (Surface.px_height s) in
  let n = Int.min available ((max_int lsr 2) / Ladder.group t.ladder) in
  Ladder.set_rows t.ladder (Int.max 1 n);
  t.stamps <- Array.init n (fun _ -> stamp ());
  t.prices <- Array.make n 0;
  t.values <- Array.make_matrix n (Array.length t.fields) min_int;
  t.labels <- Array.make_matrix n (Array.length t.fields) "";
  t.cursor <- n / 2;
  t.hover <- -1

let heading = function
  | Own_bid | Own_ask -> "Own"
  | Bid -> "Bid" | Price -> "Price" | Ask -> "Ask"
  | Bid_cum | Ask_cum -> "Cum"
  | Bought -> "Buys" | Sold -> "Sells"

let value l i = function
  | Own_bid -> Ladder.own_bid l i | Own_ask -> Ladder.own_ask l i
  | Bid -> Ladder.bid l i | Ask -> Ladder.ask l i | Price -> Ladder.price l i
  | Bid_cum -> Ladder.bid_cum l i | Ask_cum -> Ladder.ask_cum l i
  | Bought -> Ladder.bought l i | Sold -> Ladder.sold l i

let colour (p : Paint.t) = function
  | Bid | Bought -> p.up
  | Ask | Sold -> p.down
  | Bid_cum | Ask_cum -> p.text
  | Own_bid | Own_ask | Price -> p.text_strong

let fill t colour x y w =
  Canvas.fill_style t.layer.ctx colour;
  Canvas.fill_rect t.layer.ctx x y w t.height

let bar t field x y w n =
  let size = Float.round (w *. float_of_int n /. float_of_int t.maximum) in
  let left = match field with Bid -> x +. w -. size | _ -> x in
  Canvas.global_alpha t.layer.ctx 0.21;
  fill t (colour t.paint field) left y size;
  Canvas.global_alpha t.layer.ctx 1.

(* A change of scale or highlight needs the same printed quantities. *)
let label t i j field n =
  if i < 0 then heading field
  else begin
    if n <> t.values.(i).(j) then begin
      t.values.(i).(j) <- n;
      t.labels.(i).(j) <- (match field with Price -> string_of_int n | _ -> if n = 0 then "" else string_of_int n)
    end;
    t.labels.(i).(j)
  end

let underlined flags = function
  | Bid -> flags land 2 <> 0
  | Ask -> flags land 4 <> 0
  | _ -> false

let row t i flags =
  let p = t.paint and c = t.layer.ctx and y = float_of_int (i + 1) *. t.height in
  let width = Surface.px_width t.layer.surface in
  fill t p.bg 0. y width;
  if i < 0 || flags <> 0 then fill t p.grid_strong 0. y width;
  let font = if i < 0 then Paint.f_axis_bold else Paint.f_axis in
  Canvas.font c p.fonts.(font);
  Canvas.text_baseline c p.middle;
  for j = 0 to Array.length t.fields - 1 do
    let field = t.fields.(j) and x = t.edges.(j) in
    let w = t.edges.(j + 1) -. x in
    let align = match field with Price -> Table_view.Centre | _ -> Table_view.Right in
    let n = if i < 0 then 0 else value t.ladder i field in
    (match field with
     | Price -> fill t p.grid x y w
     | Bid | Ask when n > 0 -> bar t field x y w n
     | _ -> ());
    if underlined flags field then begin
      Canvas.fill_style c p.line;
      Canvas.fill_rect c x (y +. t.height -. 2.) w 2.
    end;
    let text = label t i j field n in
    Table_view.cell t.cache c p ~font ~colour:(colour p field) align ~pad:(4. *. Surface.dpr t.layer.surface)
      x y w t.height text
  done

let draw t _ dirty =
  if dirty land resize <> 0 then layout t;
  let full = dirty land (resize lor restyle) <> 0 in
  if full then begin
    t.paint <- paint t.theme (Surface.dpr t.layer.surface);
    Canvas.clear_measures t.cache;
    Canvas.fill_style t.layer.ctx t.paint.bg;
    Canvas.fill_rect t.layer.ctx 0. 0. (Surface.px_width t.layer.surface) (Surface.px_height t.layer.surface);
    row t (-1) 0
  end;
  if dirty <> 0 then
    Jsx.style (Surface.root t.layer.surface) "outline"
      (if t.focused then "2px solid " ^ Theme.css t.theme.line else "none");
  Ladder.sync t.ladder;
  let maximum = Ladder.max_size t.ladder in
  let all = full || maximum <> t.maximum in
  t.maximum <- maximum;
  for i = 0 to Array.length t.stamps - 1 do
    let key = if t.focused && i = t.cursor then (match t.side with Bid -> 2 | Ask -> 4) else 0 in
    let flags = if i = t.hover then key lor 1 else key in
    let version = Ladder.version_of t.ladder i in
    if update t.stamps.(i) ~entry:i ~version ~flags || all then begin
      (* Input between a scroll and its frame must still report the price
         the user saw, even though Ladder.price has already moved. *)
      t.prices.(i) <- Ladder.price t.ladder i;
      row t i flags
    end
  done;
  false

let hit t e =
  let x, y = Pointer.pos (Surface.root t.layer.surface) e and dpr = Surface.dpr t.layer.surface in
  column t.edges (x *. dpr), slot ~height:t.height ~rows:(Array.length t.prices) (y *. dpr)

let click t double e =
  let col, i = hit t e in
  if col >= 0 && i >= 0 then
    match side t.fields.(col) with
    | None -> if double then (Ladder.recentre t.ladder; changed t)
    | Some wing -> if not double then t.on_click wing t.prices.(i)

let key t e =
  let last = Array.length t.prices - 1 in
  let step d =
    if t.cursor + d < 0 || t.cursor + d > last then Ladder.scroll t.ladder (-d)
    else t.cursor <- t.cursor + d
  in
  let handled = match Jsx.to_string (Jsx.get e "key") with
    | "Home" -> Ladder.recentre t.ladder; t.cursor <- (last + 1) / 2; true
    | "ArrowUp" -> step (-1); true
    | "ArrowDown" -> step 1; true
    | "ArrowLeft" -> t.side <- Bid; true
    | "ArrowRight" -> t.side <- Ask; true
    | "Enter" when last >= 0 -> if not (Jsx.to_bool (Jsx.get e "repeat")) then t.on_click t.side t.prices.(t.cursor); true
    | _ -> false
  in
  if handled then (ignore (Jsx.meth e "preventDefault" [||]); changed t)

let listen t =
  let root = Surface.root t.layer.surface and remainder = ref 0. in
  let on name f =
    let k = "on" ^ name in
    Jsx.set root k (Jsx.fn1 f);
    fun () -> Jsx.set root k Jsx.null
  in
  let hover i = if i <> t.hover then (t.hover <- i; changed t) in
  let wheel e =
    let _, dy = Pointer.wheel_delta e ~page:(Surface.height t.layer.surface) in
    remainder := !remainder +. dy;
    let rows = int_of_float (!remainder /. 21.) in
    if rows <> 0 then begin
      remainder := !remainder -. float_of_int rows *. 21.;
      Ladder.scroll t.ladder (-rows);
      changed t
    end;
    ignore (Jsx.meth e "preventDefault" [||])
  in
  Jsx.style root "outlineOffset" "-2px";
  ignore (Jsx.meth root "setAttribute" [| Jsx.str "aria-label"; Jsx.str "Price ladder" |]);
  [ on "focus" (fun _ -> t.focused <- true; Frame.invalidate t.frame focus);
    on "blur" (fun _ -> t.focused <- false; Frame.invalidate t.frame focus);
    on "pointermove" (fun e -> hover (snd (hit t e)));
    on "pointerleave" (fun _ -> hover (-1));
    on "click" (click t false); on "dblclick" (click t true);
    on "keydown" (key t); on "wheel" wheel ]

let create ?(theme = Theme.dark) ?(traded = false) ?(cumulative = false)
    ?(on_click = fun _ _ -> ()) ~parent ladder =
  let surface = Surface.create ~parent 1 in
  let layer = Canvas.{surface; ctx = get (Surface.layer surface 0)} in
  let t =
    { layer; frame = Frame.create (); ladder;
      fields = Ui.Grid.ladder ~traded ~cumulative; cache = Canvas.measure_cache (); on_click;
      theme; paint = paint theme 1.; edges = [||]; height = 21.; stamps = [||]; prices = [||];
      values = [||]; labels = [||]; maximum = 0; hover = -1; cursor = 0; side = Bid; focused = false; detach = [] }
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
