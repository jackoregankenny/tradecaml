open Tradecaml
open Jsx

type hit = Name of Command.command_hit | Value of Command.value_hit

type t = {
  frame : Frame.t;
  registry : Command.registry;
  scope : string list;
  root : Jsx.t;
  input : Jsx.t;
  list : Jsx.t;
  message : Jsx.t;
  id : string;
  mutable paint : Paint.t;
  mutable shortcut : Jsx.t;
  mutable previous : Jsx.t;
  mutable visible : bool;
  mutable mounted : bool;
  mutable live : bool;
  mutable line : string;
  mutable prefix : string;
  mutable items : hit array;
  mutable active : int;
  mutable error : string;
}


let attr el key value = ignore (meth el "setAttribute" [| str key; str value |])
let text el s = set el "textContent" (str s)
let css el key colour = set (get el "style") key colour
let styles el = List.iter (fun (k, v) -> style el k v)
let crop el = styles el ["whiteSpace", "nowrap"; "overflow", "hidden"; "textOverflow", "ellipsis"]
let focus el = if not (is_nullish el) then ignore (meth el "focus" [||])
let request t = Frame.request t.frame
let close t = t.visible <- false; request t
let set_theme t theme = t.paint <- Paint.make theme 1.; request t

(* Keep the suggestions current even if Enter follows input before the
   next animation frame. Only the DOM writes wait for the frame. *)
let complete t line =
  let result = Command.complete ~scope:t.scope t.registry line in
  let commands, start =
    match result.line.command, result.line.completing with
    | None, (Name (Some _) | Nothing) ->
        let titles = Command.search ~scope:t.scope t.registry line in
        if Array.length titles > 0 then titles, 0 else result.commands, result.line.start
    | _ -> result.commands, result.line.start
  in
  t.line <- line;
  t.prefix <- String.sub line 0 start;
  t.items <- Array.append (Array.map (fun h -> Name h) commands) (Array.map (fun h -> Value h) result.values);
  t.active <- 0;
  t.error <- "";
  request t

let changed t = if t.visible then complete t t.line

let show t =
  if t.live && not t.visible then begin
    if not t.mounted then t.previous <- get document "activeElement";
    t.visible <- true;
    complete t ""
  end

let accept t run =
  let line =
    if Array.length t.items = 0 then t.line
    else t.prefix ^ (match t.items.(t.active) with Name h -> h.command.name | Value h -> h.text)
  in
  if not run then complete t (line ^ " ")
  else
    match Command.exec t.registry line with
    | Ok () -> close t
    | Error msg -> t.error <- msg; request t
    | exception _ -> t.error <- "Command failed"; request t

(* Fuzzy offsets are bytes. Group adjacent matches before crossing the
   JS string boundary, and keep whole UTF-8 characters together. *)
let marked t parent s hits =
  let span = el "span" in
  crop span;
  append_child parent span;
  let emit matched start stop =
    if stop > start then begin
      let part = el (if matched then "mark" else "span") in
      if matched then begin
        style part "background" "transparent";
        css part "color" t.paint.line;
        style part "fontWeight" "700"
      end;
      text part (String.sub s start (stop - start));
      append_child span part
    end
  in
  let pos = ref 0 and k = ref 0 and start = ref 0 and matching = ref false in
  while !pos < String.length s do
    let next = !pos + Uchar.utf_decode_length (String.get_utf_8_uchar s !pos) in
    let matched = !k < Array.length hits && hits.(!k) < next in
    while !k < Array.length hits && hits.(!k) < next do incr k done;
    if matched <> !matching then begin
      emit !matching !start !pos;
      start := !pos;
      matching := matched
    end;
    pos := next
  done;
  emit !matching !start !pos;
  span

let option_id t i = t.id ^ "-" ^ string_of_int i

let option t i item =
  let node = el "div" in
  let selected = i = t.active in
  attr node "role" "option";
  attr node "id" (option_id t i);
  attr node "aria-selected" (string_of_bool selected);
  styles node ["display", "flex"; "alignItems", "center"; "gap", "12px"; "padding", "8px 12px";
               "cursor", "pointer"; "borderRadius", "4px"];
  if selected then css node "background" t.paint.grid_strong;
  (match item with
   | Value h -> ignore (marked t node h.text h.hits)
   | Name h ->
       let title = marked t node h.command.title h.title_hits in
       style title "flex" "1";
       if not (String.equal h.command.title h.command.name) then begin
         let name = marked t node h.command.name h.name_hits in
         style name "maxWidth" "32%";
         css name "color" t.paint.text
       end;
       let keys = el "kbd" in
       crop keys;
       style keys "maxWidth" "35%";
       text keys (String.concat " / " (List.map (fun key -> Keymap.to_string key) h.keys));
       append_child node keys);
  listen ~passive:false node "mousedown" (fun e -> ignore (meth e "preventDefault" [||]));
  listen node "click" (fun _ -> t.active <- i; accept t true);
  append_child t.list node

let render t =
  let p = t.paint in
  css t.root "background" p.bg;
  css t.root "color" p.text_strong;
  css t.root "borderColor" p.border;
  css t.input "outlineColor" p.line;
  css t.message "color" p.down;
  if not (String.equal (to_string (get t.input "value")) t.line) then set t.input "value" (str t.line);
  text t.message t.error;
  text t.list "";
  Array.iteri (option t) t.items;
  if Array.length t.items = 0 then ignore (meth t.input "removeAttribute" [| str "aria-activedescendant" |])
  else begin
    attr t.input "aria-activedescendant" (option_id t t.active);
    let active = meth (get t.list "children") "item" [| int t.active |] in
    ignore (meth active "scrollIntoView" [| obj [| "block", str "nearest" |] |])
  end

let draw t _ _ =
  if t.visible <> t.mounted then begin
    t.mounted <- t.visible;
    style t.root "display" (if t.visible then "block" else "none");
    attr t.input "aria-expanded" (string_of_bool t.visible);
    if t.visible then focus t.input
    else begin focus t.previous; t.previous <- null end
  end;
  if t.visible then render t;
  false

let prevent e = ignore (meth e "preventDefault" [||])
let flag e k = to_bool (get e k)

let key t e =
  let step d =
    let n = Array.length t.items in
    if n > 0 then (t.active <- (t.active + n + d) mod n; request t)
  in
  if not (flag e "isComposing") then
    match to_string (get e "key") with
    | "Escape" -> prevent e; close t
    | "ArrowDown" -> prevent e; step 1
    | "ArrowUp" -> prevent e; step (-1)
    | "Enter" -> prevent e; if not (flag e "repeat") then accept t true
    | "Tab" when Array.length t.items > 0 && not (flag e "shiftKey") -> prevent e; accept t false
    | _ -> ()

let serial = ref 0

let create ?(theme = Theme.dark) ?(scope = []) ?(label = "Run a command") ~parent registry =
  incr serial;
  let id = "tradecaml-commands-" ^ string_of_int !serial in
  let root = el "div" and input = el "input" and list = el "div" and message = el "div" in
  let t = { frame = Frame.create (); registry; scope; root; input; list; message; id;
            paint = Paint.make theme 1.; shortcut = null; previous = null; visible = false;
            mounted = false; live = true; line = ""; prefix = ""; items = [||]; active = 0; error = "" } in
  styles root ["display", "none"; "position", "fixed"; "zIndex", "1000"; "top", "12vh"; "left", "50%";
               "transform", "translateX(-50%)"; "width", "min(540px, 94vw)"; "padding", "10px";
               "boxSizing", "border-box"; "border", "1px solid"; "borderRadius", "9px";
               "boxShadow", "0 12px 50px #0004"; "font", "14px system-ui"; "fontVariantNumeric", "tabular-nums"];
  styles input ["width", "100%"; "boxSizing", "border-box"; "padding", "10px"; "background", "transparent";
                "color", "inherit"; "font", "inherit"; "border", "0"; "outline", "2px solid"; "borderRadius", "4px"];
  styles list ["overflowY", "auto"; "maxHeight", "56vh"; "marginTop", "8px"];
  crop message;
  attr input "role" "combobox";
  attr input "aria-label" label;
  attr input "placeholder" label;
  attr input "aria-controls" id;
  attr input "aria-expanded" "false";
  attr input "aria-autocomplete" "list";
  attr input "autocomplete" "off";
  attr input "aria-describedby" (id ^ "-error");
  attr list "role" "listbox";
  attr list "id" id;
  attr list "aria-label" "Suggestions";
  attr message "role" "alert";
  attr message "id" (id ^ "-error");
  List.iter (append_child root) [input; list; message];
  append_child parent root;
  Frame.set_draw t.frame (draw t);
  set input "oninput" (fn1 (fun _ -> complete t (to_string (get input "value"))));
  set input "onkeydown" (fn1 (key t));
  set input "onblur" (fn1 (fun _ -> if t.visible then (t.previous <- null; close t)));
  t.shortcut <- fn1 (fun e ->
      if (flag e "ctrlKey" || flag e "metaKey") && not (flag e "altKey" || flag e "isComposing")
         && String.equal "k" (String.lowercase_ascii (to_string (get e "key"))) then
        (prevent e; show t));
  ignore (meth document "addEventListener" [| str "keydown"; t.shortcut |]);
  t

let destroy t =
  t.live <- false;
  Frame.cancel t.frame;
  ignore (meth document "removeEventListener" [| str "keydown"; t.shortcut |]);
  List.iter (fun k -> set t.input k null) ["oninput"; "onkeydown"; "onblur"];
  if t.mounted then focus t.previous;
  t.mounted <- false;
  t.visible <- false;
  t.previous <- null;
  text t.list "";
  remove t.root
