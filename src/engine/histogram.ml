(* Histogram bars for an indexed series (e.g. the MACD histogram), drawn
   in step with the candles: one bar per candle group, holding the group's
   most extreme value, from the zero line. Rectangles use Candles' layout
   and kinds (volume up for >= 0, volume down below). *)

type out = { mutable rects : Float.Array.t; mutable n : int }

let out () = { rects = Float.Array.create 2048; n = 0 }
let rects o = o.rects
let length o = o.n

(* Float scalars kept out of closures so they aren't boxed. *)
type geo = { mutable left : float; mutable x0 : float; mutable sx : float; mutable top : float;
             mutable y1 : float; mutable sy : float }

let geo = { left = 0.; x0 = 0.; sx = 0.; top = 0.; y1 = 0.; sy = 0. }
let[@inline] py y = Float.round (geo.top +. ((geo.y1 -. y) *. geo.sy))
let mm = Series.range ()

let[@zero_alloc] compute s (v : View.t) (r : View.rect) ~group ~origin o =
  if group <= 0 || group land (group - 1) <> 0 then invalid_arg "Histogram.compute: invalid group";
  o.n <- 0;
  let n = Series.length s in
  if n > 0 && r.width > 0. && v.x1 > v.x0 && v.y1 > v.y0 then begin
    let k = ref 0 in
    while 1 lsl !k < group do incr k done;
    let k = !k and g = Int.max 1 group in
    let i0 = Int.max 0 (int_of_float (Float.floor (v.x0 -. 0.5)) + 1) in
    let i1 = Int.min (n - 1) (int_of_float (Float.ceil (v.x1 +. 0.5)) - 1) in
    if i0 <= i1 then begin
      let j0 = (i0 + origin) asr k and j1 = (i1 + origin) asr k in
      (* At most one stride per group in the inclusive range [j0,j1]. *)
      let need = (j1 - j0 + 1) * Candles.stride in
      if need > Float.Array.length o.rects then o.rects <- Grow.floats (need + (need / 2));
      geo.left <- r.left; geo.x0 <- v.x0; geo.sx <- r.width /. (v.x1 -. v.x0);
      geo.top <- r.top; geo.y1 <- v.y1; geo.sy <- r.height /. (v.y1 -. v.y0);
      let bw = Float.max 1. (Float.floor (float_of_int g *. geo.sx *. 0.8)) in
      let half = Float.floor ((bw -. 1.) /. 2.) in
      let zero = py 0. in
      let a = o.rects and m = ref 0 in
      for j = j0 to j1 do
        let start = (j lsl k) - origin in
        let first = Int.max 0 start and last = Int.min (n - 1) (start + g - 1) in
        Series.minmax_group s start k mm;
        if mm.lo <= mm.hi then begin
          let value = if Float.abs mm.hi >= Float.abs mm.lo then mm.hi else mm.lo in
          let c =
            Float.floor (geo.left +. (((float_of_int (first + last) *. 0.5) -. geo.x0) *. geo.sx))
          in
          let y = py value in
          let top = Float.min y zero and bot = Float.max y zero in
          let bot = if bot -. top < 1. then top +. 1. else bot in
          let p = !m * Candles.stride in
          Float.Array.unsafe_set a p (c -. half);
          Float.Array.unsafe_set a (p + 1) top;
          Float.Array.unsafe_set a (p + 2) (c -. half +. bw);
          Float.Array.unsafe_set a (p + 3) bot;
          Float.Array.unsafe_set a (p + 4)
            (if value >= 0. then Candles.kind_vol_up else Candles.kind_vol_down);
          incr m
        end
      done;
      o.n <- !m
    end
  end
