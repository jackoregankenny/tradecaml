(* The chart's Canvas 2D series renderer, the baseline against WebGPU
   (see Gpu, which draws the same things). All coordinates are device
   pixels. *)

open Canvas

(* ---- Lines ----

   The chart clears the layer once per frame, then draws lines and
   rectangle batches, each clipped to its pane. *)

type series_style = {
  line : Jsx.t;
  fill_top : Jsx.t;
  fill_bottom : Jsx.t;
  filled : bool;
  width : float;  (* device px *)
}

(* The line chart's series: a line, or with [filled] a gradient under it. *)
let draw_series c (st : series_style) ~(plot : Tradecaml.View.rect) pts n =
  if st.filled then
    draw_area c ~line:st.line ~width:st.width ~fill_top:st.fill_top ~fill_bottom:st.fill_bottom
      ~base:(plot.top +. plot.height) ~clip:plot pts n
  else draw_line c ~color:st.line ~width:st.width ~clip:plot pts n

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
          circle c x y r;
          global_alpha c 0.42;
          fill_style c col;
          fill c;
          global_alpha c 0.95;
          stroke_style c col;
          line_width c 1.5;
          stroke c
        done;
        global_alpha c 1.)

(* ---- Heatmap ---- *)

module Book = Tradecaml.Book

external fset : Jsx.t -> int -> float -> unit = "caml_js_set"

(* Colour of depth byte [b] on [stops] (the theme's heat ramp), as one
   little-endian RGBA word; 0 is transparent. *)
let heat_color (stops : Tradecaml.Theme.rgba array) bright b =
  let at = Ramp.heat_at in
  let v = Float.min 1. (2. ** (float_of_int (b - bright) /. 8.)) in
  let s = ref 1 in
  while !s < 5 && v > at.(!s) do incr s done;
  let a = stops.(!s - 1) and c = stops.(!s) in
  let u = if b = 0 then 0. else (v -. at.(!s - 1)) /. (at.(!s) -. at.(!s - 1)) in
  let mix x y = x +. ((y -. x) *. u) in
  let ch x = Float.round (Float.min 1. (Float.max 0. x) *. 255.) in
  let alpha = if b = 0 then 0. else mix a.a c.a in
  ch (mix a.r c.r) +. (ch (mix a.g c.g) *. 256.) +. (ch (mix a.b c.b) *. 65536.) +. (ch alpha *. 16777216.)

(* As in fs_heat, the square root of the size relative to the brightest
   keeps small orders visible. A new brightest needs no texture upload. *)
let lut = ref ([||], ([||] : Tradecaml.Theme.rgba array), -1)

let heat_lut stops bright =
  let colors, prev, last = !lut in
  if prev == stops && last = bright then colors
  else begin
    let colors = Array.init 256 (heat_color stops bright) in
    lut := colors, stops, bright;
    colors
  end

(* Groups [j0, j0 + w) of level [k] by rows (rb - h, rb], one pixel each,
   top row first, into the canvas [image]. *)
let heat_image image book ~k ~j0 ~w ~rb ~h lut =
  if Jsx.to_int (Jsx.get image "width") <> w then Jsx.set image "width" (Jsx.int w);
  if Jsx.to_int (Jsx.get image "height") <> h then Jsx.set image "height" (Jsx.int h);
  let c2 = Jsx.call image "getContext" [| Jsx.str "2d" |] in
  let img = Jsx.call c2 "createImageData" [| Jsx.int w; Jsx.int h |] in
  let px = Jsx.new_ (Jsx.get Jsx.global "Uint32Array") [| Jsx.get (Jsx.get img "data") "buffer" |] in
  for x = 0 to w - 1 do
    let bytes = Book.column book ~k ~j:(j0 + x) in
    for y = 0 to h - 1 do
      let byte = Char.code (Bytes.get bytes (rb - y)) in
      if byte > 0 then fset px ((y * w) + x) lut.(byte)
    done
  done;
  ignore (Jsx.call c2 "putImageData" [| img; Jsx.int 0; Jsx.int 0 |])

(* [image] stretched over [x, x + w) and [top, bottom), unsmoothed. *)
let blit c image ~(clip : Tradecaml.View.rect) ~x ~w ~top ~bottom =
  clipped c clip (fun () ->
      smoothing c false;
      draw_image c image x top w (bottom -. top))

(* The visible depth of [book] at level [k] (groups of 2^k bars) as a small
   image, one pixel per group and price row, scaled over the plot. The same
   arguments as Gpu.heatmap, plus a scratch canvas kept between frames. *)
let heatmap c ~image book (v : Tradecaml.View.t) (pr : Tradecaml.View.rect) ~k ~log ~stops =
  let n = Book.length book and rows = Book.rows book in
  if n > Book.first book && rows > 0 then begin
    let org = Book.origin book and tick = Book.tick book and r0 = Book.row0 book in
    let j0, j1 = Book.visible book ~k ~x0:v.x0 ~x1:v.x1 in
    let price y = if log then exp y else y in
    let ra = Int.max 0 (int_of_float (Float.floor (price v.y0 /. tick)) - r0) in
    let rb = Int.min (rows - 1) (int_of_float (Float.floor (price v.y1 /. tick)) - r0) in
    if j0 <= j1 && ra <= rb then begin
      heat_image image book ~k ~j0 ~w:(j1 - j0 + 1) ~rb ~h:(rb - ra + 1)
        (heat_lut stops (Book.brightest book ~k ~j0 ~j1));
      let sx = pr.width /. (v.x1 -. v.x0) and g = float_of_int (1 lsl k) in
      let py p = pr.top +. ((v.y1 -. (if log then Tradecaml.View.log_y p else p)) *. (pr.height /. (v.y1 -. v.y0))) in
      let px i = pr.left +. ((float_of_int i -. 0.5 -. v.x0) *. sx) in
      (* The end groups may reach past the bars we have. *)
      let left = Float.max pr.left (px (Book.first book)) in
      let right = Float.min (pr.left +. pr.width) (px n) in
      blit c image ~clip:{ pr with left; width = right -. left }
        ~x:(px ((j0 lsl k) - org))
        ~w:(float_of_int (j1 - j0 + 1) *. g *. sx)
        ~top:(py (float_of_int (r0 + rb + 1) *. tick)) ~bottom:(py (float_of_int (r0 + ra) *. tick))
    end
  end
