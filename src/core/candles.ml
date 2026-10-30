(* Candle and volume geometry, with level of detail.

   Bar i sits at x = i, so the view is in bar units. When bars get narrower
   than [min_px], consecutive bars are merged into groups of 2^k (first
   open, highest high, lowest low, last close, summed volume) and one candle
   is drawn per group. Groups are pinned to multiples of 2^k, so panning
   never reshuffles them.

   Level k (groups of 2^k) is built from level k-1 and cached. Edits and
   appends invalidate only the groups at or after the first touched index,
   so a live tick recomputes one group per level. Output is axis-aligned
   rectangles snapped to device pixels, which both renderers fill as is. *)

let kind_up = 0.
let kind_down = 1.
let kind_vol_up = 2.
let kind_vol_down = 3.
let stride = 5

type level = {
  mutable o : Float.Array.t;
  mutable h : Float.Array.t;
  mutable l : Float.Array.t;
  mutable c : Float.Array.t;
  mutable v : Float.Array.t;
  mutable valid : int;  (* entries [0, valid) are up to date *)
}

(* Float-only, so these fields are stored unboxed. *)
type scal = { mutable vtop : float }

(* How each bar is drawn; [Hidden] keeps the volume bars (for line styles). *)
type layout = Body | Hollow | Ohlc | Hidden

type out = {
  mutable rects : Float.Array.t;  (* x0 y0 x1 y1 kind, device px *)
  mutable n_candle : int;
  mutable n_volume : int;
  mutable group : int;
  mutable visible : int;
  mutable drawn : int;
  mutable owner : Bars.t;
  mutable ver : int;
  mutable levels : level array;  (* index k: groups of 2^k; 0 unused *)
  base : level;  (* the bars themselves, refreshed every call *)
  f : scal;
  mutable log : bool;  (* log price scale: map prices through View.log_y *)
  mutable layout : layout;
}

let empty () =
  let e = Float.Array.create 0 in
  { o = e; h = e; l = e; c = e; v = e; valid = 0 }

let no_bars = Bars.create ~capacity:1 ()

let out () =
  {
    rects = Float.Array.create 4096; n_candle = 0; n_volume = 0; group = 1; visible = 0;
    drawn = 0; owner = no_bars; ver = -1; levels = [||]; base = empty ();
    f = { vtop = 0. }; log = false; layout = Body;
  }

let set_log o b = o.log <- b
let set_layout o l = o.layout <- l
let rects o = o.rects
let candle_rects o = o.n_candle
let volume_rects o = o.n_volume
let group o = o.group
let visible o = o.visible
let drawn o = o.drawn
let volume_top o = o.f.vtop

(* Max/min that skip NaN on either side. *)
let[@inline] fmax (a : float) b = if b > a || a <> a then b else a
let[@inline] fmin (a : float) b = if b < a || a <> a then b else a

let level o k =
  if k >= Array.length o.levels then begin
    let a = Array.init (k + 4) (fun _ -> empty ()) in
    Array.blit o.levels 0 a 0 (Array.length o.levels);
    o.levels <- a
  end;
  o.levels.(k)

let entries n k = (n + (1 lsl k) - 1) lsr k

(* Make level k (k >= 1) valid for [n] bars, from level k - 1. *)
let rec ensure o n k =
  let lv = level o k in
  let need = entries n k in
  if lv.valid < need then begin
    let src = if k = 1 then o.base else (ensure o n (k - 1); o.levels.(k - 1)) in
    let src_n = entries n (k - 1) in
    (* Headroom like the bars', so live appends rarely copy a level. *)
    let g a =
      if need <= Float.Array.length a then a
      else begin
        let b = Float.Array.create (need + (need / 8) + 64) in
        Float.Array.blit a 0 b 0 lv.valid;
        b
      end
    in
    lv.o <- g lv.o; lv.h <- g lv.h; lv.l <- g lv.l; lv.c <- g lv.c; lv.v <- g lv.v;
    for j = lv.valid to need - 1 do
      let a = 2 * j in
      let b = Int.min (a + 1) (src_n - 1) in
      let get arr i = Float.Array.unsafe_get arr i in
      Float.Array.unsafe_set lv.o j (get src.o a);
      Float.Array.unsafe_set lv.c j (get src.c b);
      Float.Array.unsafe_set lv.h j (fmax (get src.h a) (get src.h b));
      Float.Array.unsafe_set lv.l j (fmin (get src.l a) (get src.l b));
      let va = get src.v a in
      let va = if va <> va then 0. else va in
      let vb = if b > a then get src.v b else 0. in
      let vb = if vb <> vb then 0. else vb in
      Float.Array.unsafe_set lv.v j (va +. vb)
    done;
    lv.valid <- need
  end

let sync o bars =
  let n = Bars.length bars in
  let b = o.base in
  b.o <- Bars.unsafe_open bars; b.h <- Bars.unsafe_high bars; b.l <- Bars.unsafe_low bars;
  b.c <- Bars.unsafe_close bars; b.v <- Bars.unsafe_volume bars; b.valid <- n;
  let from = if o.owner == bars then Bars.min_edit_since bars o.ver else 0 in
  if from < max_int then
    for k = 1 to Array.length o.levels - 1 do
      let lv = o.levels.(k) in
      lv.valid <- Int.min lv.valid (from lsr k)
    done;
  o.owner <- bars;
  o.ver <- Bars.version bars

let[@inline] emit o r x0 y0 x1 y1 kind =
  let a = o.rects and p = r * stride in
  Float.Array.unsafe_set a p x0;
  Float.Array.unsafe_set a (p + 1) y0;
  Float.Array.unsafe_set a (p + 2) x1;
  Float.Array.unsafe_set a (p + 3) y1;
  Float.Array.unsafe_set a (p + 4) kind

(* Per-call scalars in a float-only record: helpers that take and return
   floats would otherwise box them on every candle. *)
type geo = {
  mutable left : float;
  mutable x0 : float;
  mutable sx : float;
  mutable top : float;
  mutable y1 : float;
  mutable sy : float;
  mutable lg : float;  (* 1 on a log price scale *)
}

let geo = { left = 0.; x0 = 0.; sx = 0.; top = 0.; y1 = 0.; sy = 0.; lg = 0. }

let[@inline] py y =
  let y = if geo.lg > 0. then View.log_y y else y in
  Float.round (geo.top +. ((geo.y1 -. y) *. geo.sy))

(* Pixel column of the centre of bars [first, last]. *)
let[@inline] column first last =
  Float.floor (geo.left +. (((float_of_int (first + last) *. 0.5) -. geo.x0) *. geo.sx))

(* Emit and advance; top-level and inlined so its floats aren't boxed. *)
let[@inline] rect o r x0 y0 x1 y1 kind =
  emit o !r x0 y0 x1 y1 kind;
  incr r

let compute bars (v : View.t) ~(price : View.rect) ~(volume : View.rect) ~min_px ~wick o =
  o.n_candle <- 0;
  o.n_volume <- 0;
  o.visible <- 0;
  o.drawn <- 0;
  o.f.vtop <- 0.;
  let n = Bars.length bars in
  sync o bars;
  if n > 0 && price.width > 0. && v.x1 > v.x0 && v.y1 > v.y0 then begin
    let sx = price.width /. (v.x1 -. v.x0) in
    let k = ref 0 in
    while float_of_int (1 lsl !k) *. sx < min_px && 1 lsl !k < n do incr k done;
    let k = !k in
    let g = 1 lsl k in
    o.group <- g;
    if k > 0 then ensure o n k;
    let src = if k = 0 then o.base else o.levels.(k) in
    (* Bar i occupies [i - 0.5, i + 0.5]: keep those overlapping the view. *)
    let i0 = Int.max 0 (int_of_float (Float.floor (v.x0 -. 0.5)) + 1) in
    let i1 = Int.min (n - 1) (int_of_float (Float.ceil (v.x1 +. 0.5)) - 1) in
    if i0 <= i1 then begin
      o.visible <- i1 - i0 + 1;
      let j0 = i0 lsr k and j1 = i1 lsr k in
      let cnt = j1 - j0 + 1 in
      o.drawn <- cnt;
      let need = 7 * cnt * stride in
      if need > Float.Array.length o.rects then o.rects <- Float.Array.create (need + (need / 2));
      geo.left <- price.left;
      geo.x0 <- v.x0;
      geo.sx <- sx;
      geo.top <- price.top;
      geo.y1 <- v.y1;
      geo.sy <- price.height /. (v.y1 -. v.y0);
      geo.lg <- (if o.log then 1. else 0.);
      (* Body and wick widths, with matching parity so the wick is centred. *)
      let bw = Float.max 1. (Float.floor (float_of_int g *. sx *. 0.8)) in
      let ww = Float.min bw (Float.max 1. (Float.round wick)) in
      let bw = if Float.rem (bw -. ww) 2. <> 0. then bw -. 1. else bw in
      let half_b = Float.floor ((bw -. 1.) /. 2.) and half_w = Float.floor ((ww -. 1.) /. 2.) in
      let thin = bw <= ww in
      (* Hollow bodies need room for two edges and a gap. *)
      let outline = bw > (2. *. ww) +. 1. in
      let r = ref 0 in
      (match o.layout with
      | Hidden -> ()
      | Body | Hollow | Ohlc ->
          for j = j0 to j1 do
            let op = Float.Array.unsafe_get src.o j and cl = Float.Array.unsafe_get src.c j in
            if op = op && cl = cl then begin
              let hi = Float.Array.unsafe_get src.h j and lo = Float.Array.unsafe_get src.l j in
              let first = j lsl k in
              let c = column first (Int.min (n - 1) (first + g - 1)) in
              let top = Float.max op cl and bot = Float.min op cl in
              let wt = py (fmax hi top) and wb = py (fmin lo bot) in
              let wb = if wb -. wt < 1. then wt +. 1. else wb in
              let bt = py top and bb = py bot in
              let bb = if bb -. bt < 1. then bt +. 1. else bb in
              let wx = c -. half_w and bx = c -. half_b in
              (* NaN only on a log scale with prices <= 0: nothing to draw. *)
              if wt = wt && wb = wb && bt = bt && bb = bb then
                match o.layout with
                | Body | Hidden ->
                    let kind = if cl >= op then kind_up else kind_down in
                    rect o r wx wt (wx +. ww) wb kind;
                    if not thin then rect o r bx bt (bx +. bw) bb kind
                | Hollow ->
                    (* Coloured against the previous close; hollow when rising. *)
                    let prev = if j > 0 then Float.Array.unsafe_get src.c (j - 1) else op in
                    let kind = if cl >= prev then kind_up else kind_down in
                    if cl > op && outline then begin
                      if bt > wt then rect o r wx wt (wx +. ww) bt kind;
                      if wb > bb then rect o r wx bb (wx +. ww) wb kind;
                      rect o r bx bt (bx +. ww) bb kind;
                      rect o r (bx +. bw -. ww) bt (bx +. bw) bb kind;
                      rect o r (bx +. ww) bt (bx +. bw -. ww) (bt +. ww) kind;
                      rect o r (bx +. ww) (bb -. ww) (bx +. bw -. ww) bb kind
                    end
                    else begin
                      rect o r wx wt (wx +. ww) wb kind;
                      if not thin then rect o r bx bt (bx +. bw) bb kind
                    end
                | Ohlc ->
                    (* High-low bar, open tick to the left, close to the right. *)
                    let kind = if cl >= op then kind_up else kind_down in
                    rect o r wx wt (wx +. ww) wb kind;
                    if not thin then begin
                      let oy = py op -. half_w and cy = py cl -. half_w in
                      rect o r bx oy wx (oy +. ww) kind;
                      rect o r (wx +. ww) cy (bx +. bw) (cy +. ww) kind
                    end
            end
          done);
      o.n_candle <- !r;
      if volume.height > 0. then begin
        let vmax = ref 0. in
        for j = j0 to j1 do
          vmax := fmax !vmax (Float.Array.unsafe_get src.v j)
        done;
        let vtop = !vmax *. 1.1 in
        o.f.vtop <- vtop;
        if vtop > 0. then begin
          let bottom = Float.round (volume.top +. volume.height) in
          let sv = volume.height /. vtop in
          for j = j0 to j1 do
            let vol = Float.Array.unsafe_get src.v j in
            if vol > 0. then begin
              let op = Float.Array.unsafe_get src.o j and cl = Float.Array.unsafe_get src.c j in
              let kind = if cl >= op then kind_vol_up else kind_vol_down in
              let first = j lsl k in
              let c = column first (Int.min (n - 1) (first + g - 1)) in
              let top = Float.min (bottom -. 1.) (Float.round (bottom -. (vol *. sv))) in
              emit o !r (c -. half_b) top (c -. half_b +. bw) bottom kind;
              incr r
            end
          done
        end
      end;
      o.n_volume <- !r - o.n_candle
    end
  end

(* Build every merged level now, so the first zoom-out doesn't pay for it. *)
let warm bars o =
  sync o bars;
  let n = Bars.length bars in
  let k = ref 1 in
  while 1 lsl !k < n do incr k done;
  if n > 1 then ensure o n !k

(* Aggregated OHLCV of the group holding bar [i] at the last call's level,
   for crosshair readouts. *)
let level_of o k = if k = 0 then o.base else o.levels.(k)

let group_index o i =
  let k = ref 0 in
  while 1 lsl !k < o.group do incr k done;
  (!k, i lsr !k)

let group_open o i = let k, j = group_index o i in Float.Array.get (level_of o k).o j
let group_high o i = let k, j = group_index o i in Float.Array.get (level_of o k).h j
let group_low o i = let k, j = group_index o i in Float.Array.get (level_of o k).l j
let group_close o i = let k, j = group_index o i in Float.Array.get (level_of o k).c j
let group_volume o i = let k, j = group_index o i in Float.Array.get (level_of o k).v j
