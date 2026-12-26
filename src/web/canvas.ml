(* Thin Canvas 2D bindings. Style arguments are JS strings built ahead
   (see Paint), so a frame converts no strings. *)

type t = Jsx.t

let get canvas : t =
  Jsx.call canvas "getContext" [| Jsx.str "2d"; Jsx.obj [| ("alpha", Jsx.bool true) |] |]

let fill_style c (s : Jsx.t) = Jsx.set c "fillStyle" s
let stroke_style c (s : Jsx.t) = Jsx.set c "strokeStyle" s
let font c (s : Jsx.t) = Jsx.set c "font" s
let line_width c w = Jsx.set c "lineWidth" (Jsx.num w)
let text_align c (s : Jsx.t) = Jsx.set c "textAlign" s
let text_baseline c (s : Jsx.t) = Jsx.set c "textBaseline" s
let set_dash c (d : Jsx.t) = ignore (Jsx.call c "setLineDash" [| d |])
let clear c w h = ignore (Jsx.meth c "clearRect" [| Jsx.num 0.; Jsx.num 0.; Jsx.num w; Jsx.num h |])
let fill_rect c x y w h = ignore (Jsx.meth c "fillRect" [| Jsx.num x; Jsx.num y; Jsx.num w; Jsx.num h |])
let begin_path c = ignore (Jsx.meth c "beginPath" [||])
let move_to c x y = ignore (Jsx.meth c "moveTo" [| Jsx.num x; Jsx.num y |])
let line_to c x y = ignore (Jsx.meth c "lineTo" [| Jsx.num x; Jsx.num y |])
let stroke c = ignore (Jsx.meth c "stroke" [||])
let fill c = ignore (Jsx.meth c "fill" [||])
let save c = ignore (Jsx.meth c "save" [||])
let restore c = ignore (Jsx.meth c "restore" [||])
let close_path c = ignore (Jsx.meth c "closePath" [||])
let rect c x y w h = ignore (Jsx.meth c "rect" [| Jsx.num x; Jsx.num y; Jsx.num w; Jsx.num h |])
let clip c = ignore (Jsx.meth c "clip" [||])

let fill_text c s x y =
  ignore (Jsx.call c "fillText" [| Jsx.str s; Jsx.num x; Jsx.num y |])

(* Text outlined in [halo] (the background), then filled: legible over
   candles and lines. *)
let halo_text c ~(halo : Jsx.t) ~width s x y =
  ignore (Jsx.call c "save" [||]);
  Jsx.set c "strokeStyle" halo;
  Jsx.set c "lineWidth" (Jsx.num width);
  Jsx.set c "lineJoin" (Jsx.str "round");
  ignore (Jsx.call c "strokeText" [| Jsx.str s; Jsx.num x; Jsx.num y |]);
  ignore (Jsx.call c "restore" [||]);
  fill_text c s x y

let round_rect c x y w h r =
  begin_path c;
  ignore (Jsx.call c "roundRect" [| Jsx.num x; Jsx.num y; Jsx.num w; Jsx.num h; Jsx.num r |]);
  fill c

let global_alpha c a = Jsx.set c "globalAlpha" (Jsx.num a)
let smoothing c on = Jsx.set c "imageSmoothingEnabled" (Jsx.bool on)

let draw_image c image x y w h =
  ignore (Jsx.call c "drawImage" [| image; Jsx.num x; Jsx.num y; Jsx.num w; Jsx.num h |])

(* Just over 2 pi, so the arc closes. *)
let arc c x y r = ignore (Jsx.meth c "arc" [| Jsx.num x; Jsx.num y; Jsx.num r; Jsx.num 0.; Jsx.num 6.2832 |])

let circle c x y r =
  begin_path c;
  arc c x y r

(* Crisp 1-device-pixel lines. *)
let hline c x0 x1 y =
  let y = Float.floor y +. 0.5 in
  move_to c x0 y;
  line_to c x1 y

let vline c x y0 y1 =
  let x = Float.floor x +. 0.5 in
  move_to c x y0;
  line_to c x y1

(* ---- Text width cache ----

   measureText is a layout call; axis labels repeat frame after frame, so
   widths are kept in a direct-mapped table keyed by (font slot, text). *)

let slots = 512

type measure = {
  keys : string array;
  fonts : int array;
  widths : float array;
}

let measure_cache () =
  { keys = Array.make slots ""; fonts = Array.make slots (-1); widths = Array.make slots 0. }

let clear_measures m = Array.fill m.fonts 0 slots (-1)

let hash font s =
  let h = ref (font * 31) in
  for i = 0 to String.length s - 1 do
    h := (!h * 31) + Char.code (String.unsafe_get s i)
  done;
  !h land (slots - 1)

(* [font] identifies the font currently set on [c]. *)
let measure m c ~font s =
  let k = hash font s in
  if m.fonts.(k) = font && String.equal m.keys.(k) s then m.widths.(k)
  else begin
    let w = Jsx.fl (Jsx.call c "measureText" [| Jsx.str s |]) "width" in
    m.keys.(k) <- s;
    m.fonts.(k) <- font;
    m.widths.(k) <- w;
    w
  end

(* ---- Paths ---- *)

let clipped c (r : Tradecaml.View.rect) f =
  save c;
  begin_path c;
  rect c r.left r.top r.width r.height;
  clip c;
  f ();
  restore c

(* Trace an LOD polyline (breaks start a new subpath); returns the first
   and last x drawn, for closing a fill. *)
let trace c pts n =
  let first_x = ref nan and last_x = ref nan in
  let pen = ref false in
  for k = 0 to n - 1 do
    let x = Float.Array.unsafe_get pts (2 * k) and y = Float.Array.unsafe_get pts ((2 * k) + 1) in
    if x >= Tradecaml.Lod.break then pen := false
    else begin
      if !pen then line_to c x y
      else begin
        move_to c x y;
        pen := true
      end;
      if Float.is_nan !first_x then first_x := x;
      last_x := x
    end
  done;
  (!first_x, !last_x)

let stroke_line c ~(color : Jsx.t) ~width pts n =
  begin_path c;
  ignore (trace c pts n);
  Jsx.set c "lineJoin" (Jsx.str "round");
  Jsx.set c "lineCap" (Jsx.str "round");
  line_width c width;
  stroke_style c color;
  stroke c

(* A line with a vertical gradient fill from it to y = [base], clipped. *)
let draw_area c ~(line : Jsx.t) ~width ~(fill_top : Jsx.t) ~(fill_bottom : Jsx.t) ~base
    ~(clip : Tradecaml.View.rect) pts n =
  if n >= 2 then
    clipped c clip (fun () ->
        begin_path c;
        let first_x, last_x = trace c pts n in
        line_to c last_x base;
        line_to c first_x base;
        close_path c;
        let g =
          Jsx.call c "createLinearGradient"
            [| Jsx.num 0.; Jsx.num clip.top; Jsx.num 0.; Jsx.num (clip.top +. clip.height) |]
        in
        ignore (Jsx.call g "addColorStop" [| Jsx.num 0.; fill_top |]);
        ignore (Jsx.call g "addColorStop" [| Jsx.num 1.; fill_bottom |]);
        Jsx.set c "fillStyle" g;
        fill c;
        stroke_line c ~color:line ~width pts n)

let draw_line c ~color ~width ~(clip : Tradecaml.View.rect) pts n =
  if n >= 2 then clipped c clip (fun () -> stroke_line c ~color ~width pts n)

type layer = { surface : Surface.t; ctx : t }
