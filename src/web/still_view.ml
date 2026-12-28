open Tradecaml
module Plot = Still_plot

type t = {
  plot : Plot.t;
  frame : Frame.t;
  mutable theme : Theme.t;
  mutable cursor : int;
  mutable keyboard : bool;
  mutable focused : bool;
  mutable events : string list;
}

let changed t =
  Plot.update t.plot;
  Frame.invalidate t.frame 1

let outline t =
  let colour = if t.focused then "2px solid " ^ Theme.css t.theme.line else "none" in
  Jsx.style (Surface.root t.plot.surface) "outline" colour

let set_theme t theme =
  t.theme <- theme;
  outline t;
  Plot.restyle t.plot theme;
  Frame.invalidate t.frame 1

let listen t =
  let p = t.plot and root = Surface.root t.plot.surface in
  let cursor i keyboard =
    if i <> t.cursor || keyboard <> t.keyboard then begin
      t.cursor <- i; t.keyboard <- keyboard;
      Frame.request t.frame
    end
  in
  let clear _ = cursor (-1) false in
  let point e =
    let x,y = Pointer.pos root e and d = Plot.dpr p in
    let at = (x *. d -. Plot.left p) /. Plot.span p in
    if p.n > 0 && at >= -0.02 && at <= 1.02 && y *. d >= Plot.top p && y *. d <= Plot.bottom p then
      cursor (int_of_float (Float.round (Float.max 0. (Float.min 1. at) *. float (p.n - 1)))) false
    else clear e
  in
  let key e =
    let jump i = ignore (Jsx.meth e "preventDefault" [||]); cursor i (i >= 0) in
    if p.n > 0 then match Jsx.to_string (Jsx.get e "key") with
      | "ArrowLeft" -> jump (if t.cursor < 0 then p.n - 1 else Int.max 0 (t.cursor - 1))
      | "ArrowRight" -> jump (Int.min (p.n - 1) (t.cursor + 1))
      | "Home" -> jump 0
      | "End" -> jump (p.n - 1)
      | "Escape" -> jump (-1)
      | _ -> ()
  in
  let on name f = Jsx.set root name (Jsx.fn1 f); name in
  [ on "onkeydown" key; on "onpointermove" point; on "onpointerdown" point;
    on "onpointerleave" (fun e ->
        if not t.keyboard && not (Jsx.to_string (Jsx.get e "pointerType") = "touch") then clear e);
    on "onpointercancel" clear;
    on "onfocus" (fun _ -> t.focused <- true; outline t);
    on "onblur" (fun e -> t.focused <- false; outline t; clear e) ]

let create ?(theme = Theme.dark) ?(format = Text.number ~decimals:2) ?(unit = "day") ?label ~parent history =
  let number i = unit ^ " " ^ Text.group (string_of_int (i + 1)) in
  let label, within = match label with
    | Some f -> f, f
    | None -> (fun i -> String.capitalize_ascii (number i)), number
  in
  let surface = Surface.create ~parent 2 in
  let plot = Plot.create surface theme history format unit label within in
  let t = { plot; frame = Frame.create (); theme; cursor = -1; keyboard = false; focused = false; events = [] } in
  Frame.set_draw t.frame (fun _ dirty ->
      if dirty land 1 <> 0 then Plot.draw plot;
      Plot.inspect plot t.cursor t.keyboard;
      false);
  t.events <- listen t;
  let layout () = ignore (Surface.layout surface); set_theme t t.theme in
  Surface.on_resize surface layout;
  layout (); changed t; t

let destroy t =
  Frame.cancel t.frame;
  List.iter (fun k -> Jsx.set (Surface.root t.plot.surface) k Jsx.null) t.events;
  t.events <- [];
  Surface.destroy t.plot.surface
