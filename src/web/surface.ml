open Tradecaml

type t = {
  root : Jsx.t;
  layers : Jsx.t array;
  min_css : float;
  mutable css_w : float;
  mutable css_h : float;
  mutable dpr : float;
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
  { root; layers; min_css; css_w = 0.; css_h = 0.; dpr = 1.; observer = Jsx.null }

let root s = s.root
let layer s i = s.layers.(i)
let width s = s.css_w
let height s = s.css_h
let dpr s = s.dpr

let size s cv =
  Jsx.set cv "width" (Jsx.int (int_of_float (Float.round (s.css_w *. s.dpr))));
  Jsx.set cv "height" (Jsx.int (int_of_float (Float.round (s.css_h *. s.dpr))));
  Jsx.style cv "width" (Text.fixed 2 s.css_w ^ "px");
  Jsx.style cv "height" (Text.fixed 2 s.css_h ^ "px")

let layout s =
  s.css_w <- Float.max s.min_css (Jsx.fl s.root "clientWidth");
  s.css_h <- Float.max s.min_css (Jsx.fl s.root "clientHeight");
  let dpr = Float.max 1. (Jsx.fl Jsx.window "devicePixelRatio") in
  let changed = dpr <> s.dpr in
  s.dpr <- dpr;
  Array.iter (size s) s.layers;
  changed

let on_resize s f =
  let ro = Jsx.new_ (Jsx.get Jsx.global "ResizeObserver") [| Jsx.fn1 (fun _ -> f ()) |] in
  ignore (Jsx.call ro "observe" [| s.root |]);
  s.observer <- ro

let replace s i cv =
  ignore (Jsx.call s.root "insertBefore" [| cv; s.layers.(i) |]);
  Jsx.remove s.layers.(i);
  s.layers.(i) <- cv;
  size s cv

let destroy s =
  if not (Jsx.is_nullish s.observer) then ignore (Jsx.call s.observer "disconnect" [||]);
  Jsx.remove s.root
