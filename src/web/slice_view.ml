open Tradecaml
module Charts = Slice.Charts
module Plot = Slice_plot

type measure = Plot.measure = Average | Total

type panel = {
  plot : Plot.t;
  header : Jsx.t;
  range : Jsx.t;
  clear : Jsx.t;
  status : Jsx.t;
  mutable cursor : int;
  mutable anchor : int;
  mutable keyboard : bool;
  mutable left : int;  (* the selection as the user last left it *)
  mutable right : int;
  mutable said : string;
  mutable first : int;
  mutable last : int;
  mutable shown : string;
  mutable detach : (unit -> unit) list;
}

type t = {
  charts : Charts.t;
  frame : Frame.t;
  format : float -> string;
  noun : string;
  mutable theme : Theme.t;
  mutable measure : measure;
  mutable panels : panel list;
  mutable dragging : bool;
  mutable on_select : unit -> unit;
  mutable destroyed : bool;
}

let changed t = Frame.request t.frame
let set_on_select t f = t.on_select <- f
let set_measure t measure = t.measure <- measure; changed t
let root p = Surface.root p.plot.surface
let attr el name s = ignore (Jsx.meth el "setAttribute" [| Jsx.str name; Jsx.str s |])
let styles el = List.iter (fun (k, v) -> Jsx.style el k v)
let content el s = Jsx.set el "textContent" (Jsx.str s)

let restyle t p =
  let theme = t.theme in
  Plot.restyle p.plot theme;
  styles p.header ["color", Theme.css theme.text_strong; "fontFamily", theme.font];
  Jsx.style p.range "color" (Theme.css theme.text);
  styles p.clear ["color", Theme.css theme.line; "border", "1px solid " ^ Theme.css theme.border]

let set_theme t theme =
  t.theme <- theme;
  List.iter (restyle t) t.panels;
  changed t

let draw t _ _ =
  let selections = ref 0 in
  for chart = 0 to Charts.charts t.charts - 1 do
    if Charts.first t.charts ~chart >= 0 then incr selections
  done;
  List.iter (fun p ->
      let plot = p.plot and chart = p.plot.chart in
      let first = Charts.first t.charts ~chart and last = Charts.last t.charts ~chart in
      let filtered = !selections > (if first < 0 then 0 else 1) in
      Plot.draw plot t.measure ~dragging:t.dragging ~filtered ~cursor:p.cursor ~first ~last;
      if first <> p.first || last <> p.last then begin
        p.first <- first;
        p.last <- last;
        let range = Plot.range plot first last in
        p.shown <- range;
        content p.range range;
        attr p.range "title" range;
        Jsx.set p.clear "hidden" (Jsx.bool (first < 0))
      end;
      let words =
        let selected = if first < 0 then "No selection" else "Selected " ^ p.shown in
        if p.keyboard && p.cursor >= 0 then begin
          String.concat ". " (Plot.describe plot p.cursor) ^ ". " ^ selected ^ ". " ^ Text.group (string_of_int (Charts.kept t.charts).#rows) ^ " " ^ t.noun ^ " kept."
        end else if t.dragging then p.said else selected
      in
      if words <> p.said then (p.said <- words; content p.status words)) t.panels;
  false

let create ?(theme = Theme.dark) ?(measure = Average) ?(format = Text.number ~decimals:2) ?(noun = "trades") charts =
  let t = { charts; theme; measure; format; noun; frame = Frame.create (); panels = []; dragging = false;
            on_select = ignore; destroyed = false } in
  Frame.set_draw t.frame (draw t);
  t

type gesture = New | Resize of int | Move of int * int

let listen t p =
  let root = root p and plot = p.plot and chart = p.plot.chart in
  let first () = Charts.first t.charts ~chart and last () = Charts.last t.charts ~chart in
  let limit = Plot.bins plot - 1 in
  let clamp i = Int.max 0 (Int.min limit i) in
  let bin x = clamp (int_of_float ((x -. Plot.left plot) /. Plot.step plot)) in
  let cursor i keyboard =
    if p.cursor <> i || p.keyboard <> keyboard then begin
      p.cursor <- i; p.keyboard <- keyboard; changed t
    end
  in
  let select a b =
    let lo = Int.min a b and hi = Int.max a b in
    p.left <- lo; p.right <- hi;
    if first () <> lo || last () <> hi then begin
      if lo < 0 then Charts.clear t.charts ~chart
      else Charts.select t.charts ~chart ~first:lo ~last:hi;
      changed t;
      t.on_select ()
    end
  in
  let gesture x =
    let lo = first () and hi = last () in
    if lo < 0 then New
    else
      let a = Plot.edge plot lo and b = Plot.edge plot (hi + 1) in
      let radius = Float.min (8. *. Plot.dpr plot) ((b -. a) *. 0.3) in
      if Float.abs (x -. a) <= radius then Resize hi
      else if Float.abs (x -. b) <= radius then Resize lo
      else if x > a && x < b then Move (lo, hi)
      else New
  in
  let pos e =
    let x, y = Pointer.pos root e and d = Plot.dpr plot in
    x *. d, y *. d
  in
  let inside x y = x >= Plot.left plot && x <= Plot.edge plot (limit + 1) && y >= 33. *. Plot.dpr plot in
  let drag = ref None and moved = ref false in
  let id e = Jsx.to_int (Jsx.get e "pointerId") in
  let down e =
    let x, y = pos e in
    if not t.dragging && inside x y && Jsx.to_int (Jsx.get e "button") = 0 then begin
      moved := false;
      t.dragging <- true;
      (* The start in bars and CSS pixels, which hold if the chart is resized. *)
      drag := Some (id e, x /. Plot.dpr plot, bin x, gesture x);
      ignore (Jsx.meth root "setPointerCapture" [| Jsx.get e "pointerId" |])
    end
  in
  let move e =
    let x, y = pos e in
    let i = bin x in
    match !drag with
    | None ->
        let over = inside x y in
        let shape = if not over then "default" else match gesture x with
          | New -> "crosshair" | Resize _ -> "ew-resize" | Move _ -> "grab"
        in
        Jsx.style root "cursor" shape;
        cursor (if over then i else -1) false
    | Some (held, start, from, action) when held = id e ->
        cursor i false;
        if !moved || Float.abs ((x /. Plot.dpr plot) -. start) >= 3. then begin
          moved := true;
          match action with
          | New -> select from i
          | Resize anchor -> select anchor i
          | Move (lo, hi) ->
              let delta = Int.max (-lo) (Int.min (limit - hi) (i - from)) in
              select (lo + delta) (hi + delta)
        end
    | Some _ -> ()
  in
  let release e =
    match !drag with
    | Some (held, _, _, _) when held = id e -> drag := None; t.dragging <- false; changed t
    | _ -> ()
  in
  let click e =
    let x, y = pos e in
    if not t.dragging && not !moved && inside x y then (cursor (bin x) false; select (bin x) (bin x))
  in
  let clear () = select (-1) (-1) in
  let key e =
    let prevent () = ignore (Jsx.meth e "preventDefault" [||]) in
    let current = if p.cursor < 0 then Int.max 0 (first ()) else p.cursor in
    let arrow delta =
      prevent ();
      let extend = Jsx.to_bool (Jsx.get e "shiftKey") in
      (* Carry on from the last key, unless the pointer or the program has
         moved the selection since. Then stretch the one on screen. *)
      let lo = first () and hi = last () in
      let fresh = not p.keyboard || p.left <> lo || p.right <> hi in
      let start =
        if extend && fresh && lo >= 0 then begin
          p.anchor <- (if delta > 0 then lo else hi);
          if delta > 0 then hi else lo
        end else begin
          if fresh then p.anchor <- current;
          current
        end
      in
      let i = clamp (start + delta) in
      cursor i true;
      if extend then select p.anchor i else (p.anchor <- i; p.left <- lo; p.right <- hi)
    in
    match Jsx.to_string (Jsx.get e "key") with
    | "ArrowLeft" -> arrow (-1)
    | "ArrowRight" -> arrow 1
    | "Enter" -> prevent (); cursor current true; p.anchor <- current; select current current
    | "Escape" ->
        prevent ();
        if Option.is_some !drag then (drag := None; t.dragging <- false; moved := true);
        cursor current true; p.anchor <- current; clear ()
    | _ -> ()
  in
  let on el name f =
    let k = "on" ^ name in
    Jsx.set el k (Jsx.fn1 f);
    fun () -> Jsx.set el k Jsx.null
  in
  let stop e = ignore (Jsx.meth e "stopPropagation" [||]) in
  [ on root "pointerenter" (fun _ -> Charts.focus t.charts ~chart);
    on root "pointerdown" down; on root "pointermove" move;
    on root "pointerup" release; on root "lostpointercapture" release;
    on root "pointercancel" (fun e -> release e; cursor (-1) false);
    on root "pointerleave" (fun _ -> if not p.keyboard then cursor (-1) false);
    on root "click" click; on root "dblclick" (fun _ -> clear ());
    on root "focus" (fun _ -> Jsx.style root "outline" ("2px solid " ^ Theme.css t.theme.line));
    on root "blur" (fun _ -> Jsx.style root "outline" "none"; cursor (-1) false);
    on root "keydown" key;
    on p.clear "keydown" (fun e ->
        if Jsx.to_string (Jsx.get e "key") = "Escape" then begin
          clear (); ignore (Jsx.meth root "focus" [||])
        end;
        stop e);
    on p.clear "click" (fun e -> stop e; clear (); ignore (Jsx.meth root "focus" [||])) ]

let mount t ~parent ~title ~chart axis =
  if t.destroyed || chart < 0 || chart >= Charts.charts t.charts
     || Charts.bins t.charts ~chart <> Slice.Axis.bins axis then invalid_arg "Slice_view.mount";
  let surface = Surface.create ~parent 1 in
  let root = Surface.root surface in
  let append parent tag =
    let el = Jsx.el tag in
    Jsx.append_child parent el; el
  in
  Jsx.style root "outlineOffset" "-2px";
  attr root "role" "application";
  attr root "aria-label" (title ^ ". Left and right inspect bars. Hold Shift to extend. Enter selects. Escape clears.");
  let header = append root "div" in
  styles header ["position", "absolute"; "top", "0"; "left", "10px"; "right", "8px"; "height", "32px";
                 "display", "flex"; "alignItems", "center"; "gap", "7px"; "fontSize", "12px"];
  let label = append header "strong" in
  let range = append header "span" in
  let clear = append header "button" in
  let status = append root "div" in
  let truncate el = styles el ["whiteSpace", "nowrap"; "textOverflow", "ellipsis"; "overflow", "hidden"] in
  truncate label; truncate range;
  styles label ["marginRight", "auto"; "fontSize", "13px"; "fontWeight", "600"];
  content label title;
  attr label "title" title;
  content clear "Clear";
  attr clear "aria-label" ("Clear " ^ title);
  attr clear "type" "button";
  Jsx.set clear "hidden" (Jsx.bool true);
  styles clear ["padding", "2px 6px"; "borderRadius", "4px"; "font", "inherit"; "cursor", "pointer";
                "background", "transparent"];
  attr status "role" "status";
  styles status ["position", "absolute"; "width", "1px"; "height", "1px"; "overflow", "hidden"; "clipPath", "inset(50%)"];
  let plot = Plot.create surface t.theme t.charts chart axis t.format t.noun in
  let p = { plot; header; range; clear; status; cursor = -1; anchor = 0; keyboard = false; left = -1; right = -1;
            said = "No selection"; first = -1; last = -1; shown = ""; detach = [] } in
  t.panels <- p :: t.panels;
  p.detach <- listen t p;
  let layout () =
    ignore (Surface.layout surface);
    restyle t p;
    changed t
  in
  Surface.on_resize surface layout;
  layout ()

let destroy t =
  Frame.cancel t.frame;
  List.iter (fun p -> List.iter (fun detach -> detach ()) p.detach; Surface.destroy p.plot.surface) t.panels;
  t.panels <- [];
  t.on_select <- ignore;
  t.destroyed <- true
