open Tradecaml

type t = {
  root : Jsx.t;
  layers : Jsx.t array;
  min_css : float;
  mutable css_w : float;
  mutable css_h : float;
  mutable dpr : float;
  mutable px_w : float;  (* every layer's size, device px *)
  mutable px_h : float;
  mutable box_w : float;  (* the observer's device-px box, 0 when unknown *)
  mutable box_h : float;
  mutable observer : Jsx.t;
}

let styles el = List.iter (fun (k, v) -> Jsx.style el k v)

let new_layer () =
  let cv = Jsx.el "canvas" in
  styles cv [ ("position", "absolute"); ("left", "0"); ("top", "0"); ("display", "block") ];
  cv

let create ?(focusable = true) ?(min_css = 1.) ~parent n =
  let root = Jsx.el "div" in
  styles root [ ("position", "relative"); ("width", "100%"); ("height", "100%"); ("overflow", "hidden") ];
  if focusable then begin
    styles root [ ("outline", "none"); ("touchAction", "none"); ("userSelect", "none") ];
    Jsx.set root "tabIndex" (Jsx.int 0)
  end;
  Jsx.append_child parent root;
  let layers = Array.init n (fun _ -> new_layer ()) in
  Array.iter (Jsx.append_child root) layers;
  { root; layers; min_css; css_w = 0.; css_h = 0.; dpr = 1.; px_w = 0.; px_h = 0.; box_w = 0.; box_h = 0.;
    observer = Jsx.null }

let root s = s.root
let layer s i = s.layers.(i)
let width s = s.css_w
let height s = s.css_h
let dpr s = s.dpr
let px_width s = s.px_w
let px_height s = s.px_h

let size s cv =
  Jsx.set cv "width" (Jsx.int (int_of_float s.px_w));
  Jsx.set cv "height" (Jsx.int (int_of_float s.px_h));
  Jsx.style cv "width" (Text.fixed 2 s.css_w ^ "px");
  Jsx.style cv "height" (Text.fixed 2 s.css_h ^ "px")

(* One axis: the observer's exact device px when it was measured at this
   CSS size, else the CSS size rounded. Rounding can miss by a pixel at a
   fractional ratio, which blurs the whole canvas. *)
let fit s ~css ~box =
  let css = Float.max s.min_css css in
  if box > 0. && Float.abs ((box /. s.dpr) -. css) < 1. then (box /. s.dpr, box)
  else (css, Float.round (css *. s.dpr))

let layout s =
  let dpr = Float.max 1. (Jsx.fl Jsx.window "devicePixelRatio") in
  let changed = dpr <> s.dpr in
  s.dpr <- dpr;
  let w, pw = fit s ~css:(Jsx.fl s.root "clientWidth") ~box:s.box_w in
  let h, ph = fit s ~css:(Jsx.fl s.root "clientHeight") ~box:s.box_h in
  s.css_w <- w; s.css_h <- h; s.px_w <- pw; s.px_h <- ph;
  Array.iter (size s) s.layers;
  changed

let take_box s entries =
  let box = Jsx.get (Jsx.get entries "0") "devicePixelContentBoxSize" in
  if not (Jsx.is_nullish box) then begin
    s.box_w <- Jsx.fl (Jsx.get box "0") "inlineSize";
    s.box_h <- Jsx.fl (Jsx.get box "0") "blockSize"
  end

(* Watching the device-pixel box also fires when only the ratio changes
   (a window moved to another monitor). Browsers without it (Safari)
   reject the option, and get the CSS box. *)
let observe ro el =
  try ignore (Jsx.call ro "observe" [| el; Jsx.obj [| ("box", Jsx.str "device-pixel-content-box") |] |])
  with _ -> ignore (Jsx.call ro "observe" [| el |])

let disconnect s = if not (Jsx.is_nullish s.observer) then ignore (Jsx.call s.observer "disconnect" [||])

let on_resize s f =
  disconnect s;
  let ro = Jsx.new_ (Jsx.get Jsx.global "ResizeObserver") [| Jsx.fn1 (fun es -> take_box s es; f ()) |] in
  observe ro s.root;
  s.observer <- ro

let replace s i cv =
  ignore (Jsx.call s.root "insertBefore" [| cv; s.layers.(i) |]);
  Jsx.remove s.layers.(i);
  s.layers.(i) <- cv;
  size s cv

let destroy s =
  disconnect s;
  Jsx.remove s.root
