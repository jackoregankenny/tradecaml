(* Thin Canvas 2D bindings, plus the Canvas 2D series renderer used as the
   baseline against WebGPU. All coordinates are device pixels. Style
   arguments are pre-built JS strings (see Chart's style cache), so a frame
   converts no strings. *)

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

let circle c x y r =
  begin_path c;
  ignore (Jsx.call c "arc" [| Jsx.num x; Jsx.num y; Jsx.num r; Jsx.num 0.; Jsx.num 6.2832 |])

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

(* ---- Series renderer ----

   The chart clears the layer once per frame, then draws lines and
   rectangle batches, each clipped to its pane. *)

type series_style = {
  line : Jsx.t;
  fill_top : Jsx.t;
  fill_bottom : Jsx.t;
  filled : bool;
  width : float;  (* device px *)
}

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

(* The line chart's series: gradient fill under a line. *)
let draw_series c (st : series_style) ~(plot : Tradecaml.View.rect) pts n =
  if n >= 2 then
    clipped c plot (fun () ->
        let bottom = plot.top +. plot.height in
        if st.filled then begin
          begin_path c;
          let first_x, last_x = trace c pts n in
          line_to c last_x bottom;
          line_to c first_x bottom;
          close_path c;
          let g =
            Jsx.call c "createLinearGradient"
              [| Jsx.num 0.; Jsx.num plot.top; Jsx.num 0.; Jsx.num bottom |]
          in
          ignore (Jsx.call g "addColorStop" [| Jsx.num 0.; st.fill_top |]);
          ignore (Jsx.call g "addColorStop" [| Jsx.num 1.; st.fill_bottom |]);
          Jsx.set c "fillStyle" g;
          fill c
        end;
        stroke_line c ~color:st.line ~width:st.width pts n)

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

(* An indicator line. *)
let draw_line c ~color ~width ~(clip : Tradecaml.View.rect) pts n =
  if n >= 2 then clipped c clip (fun () -> stroke_line c ~color ~width pts n)

(* ---- Rectangles (candles, volume, histograms) ---- *)

(* Fill the rectangles of [kind] (see Candles) among [first, first + count)
   as one path. *)
let fill_kind c rs ~first ~count kind (color : Jsx.t) =
  let stride = Tradecaml.Candles.stride in
  fill_style c color;
  begin_path c;
  for r = first to first + count - 1 do
    let p = r * stride in
    if Float.Array.unsafe_get rs (p + 4) = kind then begin
      let x0 = Float.Array.unsafe_get rs p and y0 = Float.Array.unsafe_get rs (p + 1) in
      rect c x0 y0 (Float.Array.unsafe_get rs (p + 2) -. x0) (Float.Array.unsafe_get rs (p + 3) -. y0)
    end
  done;
  fill c

let seen = Bytes.make 512 '\000'

(* Rectangles [first, first + count) of [rs], clipped; [colors] by kind. *)
let draw_rects c ~(colors : Jsx.t array) ~(clip : Tradecaml.View.rect) rs ~first ~count =
  if count > 0 && clip.height > 0. then
    clipped c clip (fun () ->
        (* One pass per kind present. *)
        Bytes.fill seen 0 (Bytes.length seen) '\000';
        for r = first to first + count - 1 do
          let k = int_of_float (Float.Array.unsafe_get rs ((r * Tradecaml.Candles.stride) + 4)) in
          if k >= 0 && k < Array.length colors then Bytes.unsafe_set seen k '\001'
        done;
        for kind = 0 to Array.length colors - 1 do
          if Bytes.unsafe_get seen kind = '\001' then
            fill_kind c rs ~first ~count (float_of_int kind) colors.(kind)
        done)

(* Trade bubbles [x y r kind] x [count]: a translucent disc with a rim. *)
let draw_bubbles c ~(colors : Jsx.t array) bs ~count ~(clip : Tradecaml.View.rect) =
  if count > 0 then
    clipped c clip (fun () ->
        for b = 0 to count - 1 do
          let x = Float.Array.get bs (4 * b) and y = Float.Array.get bs ((4 * b) + 1)
          and r = Float.Array.get bs ((4 * b) + 2) in
          let col = colors.(int_of_float (Float.Array.get bs ((4 * b) + 3))) in
          begin_path c;
          ignore (Jsx.call c "arc" [| Jsx.num x; Jsx.num y; Jsx.num r; Jsx.num 0.; Jsx.num 6.283185307 |]);
          Jsx.set c "globalAlpha" (Jsx.num 0.42);
          fill_style c col;
          fill c;
          Jsx.set c "globalAlpha" (Jsx.num 0.95);
          stroke_style c col;
          line_width c 1.5;
          stroke c
        done;
        Jsx.set c "globalAlpha" (Jsx.num 1.))

(* ---- Heatmap ---- *)

module Book = Tradecaml.Book

external fset : Jsx.t -> int -> float -> unit = "caml_js_set"

(* Colour of depth byte [b] on [stops] (the theme's heat ramp), as one
   little-endian RGBA word; 0 is transparent. *)
let heat_color (stops : Tradecaml.Theme.rgba array) b =
  let at = [| 0.; 0.1; 0.32; 0.58; 0.82; 1. |] in
  let v = float_of_int b /. 255. in
  let s = ref 1 in
  while !s < 5 && v > at.(!s) do incr s done;
  let a = stops.(!s - 1) and c = stops.(!s) in
  let u = if b = 0 then 0. else (v -. at.(!s - 1)) /. (at.(!s) -. at.(!s - 1)) in
  let mix x y = x +. ((y -. x) *. u) in
  let ch x = Float.round (Float.min 1. (Float.max 0. x) *. 255.) in
  let alpha = if b = 0 then 0. else mix a.a c.a in
  ch (mix a.r c.r) +. (ch (mix a.g c.g) *. 256.) +. (ch (mix a.b c.b) *. 65536.) +. (ch alpha *. 16777216.)

(* The table for the last stops asked for. *)
let lut = ref ([||], ([||] : Tradecaml.Theme.rgba array))

let heat_lut stops =
  if Array.length (fst !lut) = 0 || snd !lut != stops then lut := (Array.init 256 (heat_color stops), stops);
  fst !lut

(* Groups [j0, j0 + w) of level [k] by rows (rb - h, rb], one pixel each,
   top row first, into the canvas [image]. *)
let heat_image image book ~k ~j0 ~w ~rb ~h lut =
  if Jsx.to_int (Jsx.get image "width") <> w then Jsx.set image "width" (Jsx.int w);
  if Jsx.to_int (Jsx.get image "height") <> h then Jsx.set image "height" (Jsx.int h);
  let c2 = Jsx.call image "getContext" [| Jsx.str "2d" |] in
  let img = Jsx.call c2 "createImageData" [| Jsx.int w; Jsx.int h |] in
  let px = Jsx.new_ (Jsx.get Jsx.global "Uint32Array") [| Jsx.get (Jsx.get img "data") "buffer" |] in
  for x = 0 to w - 1 do
    let bytes, off = Book.column book ~k ~j:(j0 + x) in
    for y = 0 to h - 1 do
      let byte = Char.code (Bytes.unsafe_get bytes (off + rb - y)) in
      if byte > 0 then fset px ((y * w) + x) lut.(byte)
    done
  done;
  ignore (Jsx.call c2 "putImageData" [| img; Jsx.int 0; Jsx.int 0 |])

(* [image] stretched over [x, x + w) and [top, bottom), unsmoothed. *)
let blit c image ~(clip : Tradecaml.View.rect) ~x ~w ~top ~bottom =
  clipped c clip (fun () ->
      Jsx.set c "imageSmoothingEnabled" (Jsx.bool false);
      ignore (Jsx.call c "drawImage" [| image; Jsx.num x; Jsx.num top; Jsx.num w; Jsx.num (bottom -. top) |]))

(* The visible depth of [book] at level [k] (groups of 2^k bars) as a small
   image, one pixel per group and price row, scaled over the plot. The same
   arguments as Gpu.heatmap, plus a scratch canvas kept between frames. *)
let heatmap c ~image book (v : Tradecaml.View.t) (pr : Tradecaml.View.rect) ~k ~log ~stops =
  let n = Book.length book and rows = Book.rows book in
  if n > Book.first book && rows > 0 then begin
    let org = Book.origin book and tick = Book.tick book and r0 = Book.row0 book in
    Book.prepare book k;
    let a, b = Book.entries book k in
    let j0 = Int.max a ((Int.max (Book.first book) (int_of_float (Float.floor v.x0)) + org) asr k) in
    let j1 = Int.min (b - 1) ((Int.min (n - 1) (int_of_float (Float.ceil v.x1)) + org) asr k) in
    let price y = if log then exp y else y in
    let ra = Int.max 0 (int_of_float (Float.floor (price v.y0 /. tick)) - r0) in
    let rb = Int.min (rows - 1) (int_of_float (Float.floor (price v.y1 /. tick)) - r0) in
    if j0 <= j1 && ra <= rb then begin
      heat_image image book ~k ~j0 ~w:(j1 - j0 + 1) ~rb ~h:(rb - ra + 1) (heat_lut stops);
      let sx = pr.width /. (v.x1 -. v.x0) and g = float_of_int (1 lsl k) in
      let py p = pr.top +. ((v.y1 -. (if log then Tradecaml.View.log_y p else p)) *. (pr.height /. (v.y1 -. v.y0))) in
      blit c image ~clip:pr
        ~x:(pr.left +. (((float_of_int j0 *. g) -. float_of_int org -. 0.5 -. v.x0) *. sx))
        ~w:(float_of_int (j1 - j0 + 1) *. g *. sx)
        ~top:(py (float_of_int (r0 + rb + 1) *. tick)) ~bottom:(py (float_of_int (r0 + ra) *. tick))
    end
  end
