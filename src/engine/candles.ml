(* Candle and volume geometry, with level of detail.

   Bar i sits at x = i, so the view is in bar units. When bars get narrower
   than [min_px], consecutive bars are merged into groups of 2^k (first
   open, highest high, lowest low, last close, summed volume) and one candle
   is drawn per group. Groups are pinned to multiples of 2^k, so panning
   never reshuffles them.

   Level k (groups of 2^k) is built from level k-1 and cached, entries
   numbered by the bars' physical positions (see Column): entry j covers
   positions [j * 2^k, (j + 1) * 2^k). Edits and appends invalidate only the
   groups at or after the first touched bar, so a live tick recomputes one
   group per level, and history in front only adds groups (and redoes the
   one that was partial), without moving any. Output is axis-aligned
   rectangles snapped to device pixels, which both renderers fill as is. *)

let kind_up = 0.
let kind_down = 1.
let kind_vol_up = 2.
let kind_vol_down = 3.
let stride = 5

type level = {
  mutable o : Column.t;
  mutable h : Column.t;
  mutable l : Column.t;
  mutable c : Column.t;
  mutable v : Column.t;
  mutable va : int;  (* entries [va, vb) are up to date *)
  mutable vb : int;
}

(* Float-only, so these fields are stored unboxed. *)
type scal = { mutable vtop : float }

(* How each bar is drawn; [Hidden] keeps the volume bars (for line styles).
   [High_low]: a body over the whole range. [Band]: slot-wide fills from high
   to close and close to low (HLC area). [Columns]: from the close down to
   the bottom of the pane. [Volume_width]: candles as wide as their volume. *)
type layout = Body | Hollow | Ohlc | Hidden | High_low | Band | Columns | Volume_width

let kind_band_up = 9.
let kind_band_down = 10.

type out = {
  mutable rects : Float.Array.t;  (* x0 y0 x1 y1 kind, device px *)
  mutable n_candle : int;
  mutable n_volume : int;
  mutable group : int;
  mutable length : int;  (* bars at the last sync *)
  mutable visible : int;
  mutable drawn : int;
  mutable owner : Bars.t;
  mutable org : int;  (* the owner's origin *)
  mutable ver : int;
  mutable levels : level array;  (* index k: groups of 2^k; 0 unused *)
  base : level;  (* the bars themselves, refreshed every call *)
  f : scal;
  mutable log : bool;  (* log price scale: map prices through View.log_y *)
  mutable layout : layout;
}

let empty () =
  let col () = Column.create () in
  { o = col (); h = col (); l = col (); c = col (); v = col (); va = 0; vb = 0 }

let no_bars = Bars.create ()

let out () =
  {
    rects = Float.Array.create 4096; n_candle = 0; n_volume = 0; group = 1; length = 0; visible = 0;
    drawn = 0; owner = no_bars; org = 0; ver = -1; levels = [||]; base = empty ();
    f = { vtop = 0. }; log = false; layout = Body;
  }

let set_log o b = o.log <- b
let set_layout o l = o.layout <- l
let rects o = o.rects
let candle_rects o = o.n_candle
let volume_rects o = o.n_volume
let group o = o.group
let origin o = o.org
let visible o = o.visible
let drawn o = o.drawn
let volume_top o = o.f.vtop

(* Max/min that skip NaN on either side. *)
let[@inline] fmax (a : float) b = if b > a || a <> a then b else a
let[@inline] fmin (a : float) b = if b < a || a <> a then b else a

(* Room for level [k]: allocates only on growth, excluded from the steady-state check. *)
let[@zero_alloc assume] [@inline never] add_levels o k =
  let a = Array.init (k + 4) (fun _ -> empty ()) in
  Array.blit o.levels 0 a 0 (Array.length o.levels);
  o.levels <- a

let level o k =
  if k >= Array.length o.levels then add_levels o k;
  o.levels.(k)

(* The base columns cover [org,org+length). ensure reserves every
   intersecting group, clamping child reads to the previous level.
   Visible indices and checked crosshair queries select only these groups.
   Each visible group emits at most six price rects and one volume rect. *)
(* Entries of level k over physical positions [lo, hi). *)
let first_entry lo k = lo asr k
let end_entry hi k = ((hi - 1) asr k) + 1

(* Merge entries [a, b) of level k from level k - 1, whose entries
   [sa, sb) exist. *)
let fill lv src ~sa ~sb a b =
  let get = Column.raw and set = Column.raw_set in
  for j = a to b - 1 do
    let x = Int.max (2 * j) sa and y = Int.min ((2 * j) + 1) (sb - 1) in
    set lv.o j (get src.o x);
    set lv.c j (get src.c y);
    set lv.h j (fmax (get src.h x) (get src.h y));
    set lv.l j (fmin (get src.l x) (get src.l y));
    let vx = get src.v x in
    let vx = if vx <> vx then 0. else vx in
    let vy = if y > x then get src.v y else 0. in
    let vy = if vy <> vy then 0. else vy in
    set lv.v j (vx +. vy)
  done

(* Make level k (k >= 1) valid for bars at physical positions [lo, hi),
   from level k - 1. *)
let rec ensure o lo hi k =
  let lv = level o k in
  let a = first_entry lo k and b = end_entry hi k in
  if lv.va >= lv.vb then begin
    lv.va <- a;
    lv.vb <- a
  end;
  if a < lv.va || lv.vb < b then begin
    let src = if k = 1 then o.base else (ensure o lo hi (k - 1); o.levels.(k - 1)) in
    let sa = first_entry lo (k - 1) and sb = end_entry hi (k - 1) in
    let reserve c = Column.reserve_raw c a b in
    reserve lv.o; reserve lv.h; reserve lv.l; reserve lv.c; reserve lv.v;
    fill lv src ~sa ~sb a lv.va;
    fill lv src ~sa ~sb lv.vb b;
    lv.va <- a;
    lv.vb <- b
  end

let sync o bars =
  o.length <- Bars.length bars;
  o.group <- 1;
  let b = o.base and org = Bars.origin bars in
  b.o <- Bars.unsafe_open bars; b.h <- Bars.unsafe_high bars; b.l <- Bars.unsafe_low bars;
  b.c <- Bars.unsafe_close bars; b.v <- Bars.unsafe_volume bars;
  let same = o.owner == bars in
  let from = if same then Bars.min_edit_since bars o.ver else 0 in
  if not same || from = 0 then
    for k = 1 to Array.length o.levels - 1 do
      o.levels.(k).vb <- o.levels.(k).va
    done
  else
    for k = 1 to Array.length o.levels - 1 do
      let lv = o.levels.(k) in
      if from < max_int then lv.vb <- Int.min lv.vb ((from + org) asr k);
      (* The group holding the old first bar may have been partial. *)
      if org < o.org then lv.va <- Int.max lv.va ((o.org + (1 lsl k) - 1) asr k)
    done;
  o.owner <- bars;
  o.org <- org;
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

let[@zero_alloc] compute bars (v : View.t) ~(price : View.rect) ~(volume : View.rect) ~min_px ~wick o =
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
    let org = o.org in
    if k > 0 then ensure o org (org + n) k;
    let src = if k = 0 then o.base else o.levels.(k) in
    (* Bar i occupies [i - 0.5, i + 0.5]: keep those overlapping the view. *)
    let i0 = Int.max 0 (int_of_float (Float.floor (v.x0 -. 0.5)) + 1) in
    let i1 = Int.min (n - 1) (int_of_float (Float.ceil (v.x1 +. 0.5)) - 1) in
    if i0 <= i1 then begin
      o.visible <- i1 - i0 + 1;
      let j0 = (i0 + org) asr k and j1 = (i1 + org) asr k in
      let j_first = first_entry org k in
      let cnt = j1 - j0 + 1 in
      o.drawn <- cnt;
      let need = 7 * cnt * stride in
      if need > Float.Array.length o.rects then o.rects <- Grow.floats (need + (need / 2));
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
      let vmax = ref 0. and vmin = ref infinity in
      for j = j0 to j1 do
        let x = Column.raw src.v j in
        vmax := fmax !vmax x;
        vmin := fmin !vmin x
      done;
      let vmax = !vmax and vmin = !vmin in
      let bottom_px = Float.round (price.top +. price.height) in
      let r = ref 0 in
      (match o.layout with
      | Hidden -> ()
      | Body | Hollow | Ohlc | High_low | Band | Columns | Volume_width ->
          for j = j0 to j1 do
            let op = Column.raw src.o j and cl = Column.raw src.c j in
            if op = op && cl = cl then begin
              let hi = Column.raw src.h j and lo = Column.raw src.l j in
              let start = (j lsl k) - org in
              let c = column (Int.max 0 start) (Int.min (n - 1) (start + g - 1)) in
              let top = Float.max op cl and bot = Float.min op cl in
              let wt = py (fmax hi top) and wb = py (fmin lo bot) in
              let wb = if wb -. wt < 1. then wt +. 1. else wb in
              let bt = py top and bb = py bot in
              let bb = if bb -. bt < 1. then bt +. 1. else bb in
              let wx = c -. half_w and bx = c -. half_b in
              (* NaN only on a log scale with prices <= 0: nothing to draw. *)
              if wt = wt && wb = wb && bt = bt && bb = bb then
                match o.layout with
                | High_low ->
                    let kind = if cl >= op then kind_up else kind_down in
                    rect o r bx wt (bx +. Float.max bw ww) wb kind
                | Band ->
                    (* Edges at slot boundaries, so neighbours meet. *)
                    let start = (j lsl k) - org in
                    let left = Float.floor (geo.left +. ((float_of_int start -. 0.5 -. geo.x0) *. geo.sx))
                    and right =
                      Float.floor (geo.left +. ((float_of_int (start + g) -. 0.5 -. geo.x0) *. geo.sx))
                    in
                    let yc = py cl in
                    if yc > wt then rect o r left wt right yc kind_band_up;
                    if wb > yc then rect o r left yc right wb kind_band_down
                | Columns ->
                    let prev = if j > j_first then Column.raw src.c (j - 1) else op in
                    let kind = if cl >= prev then kind_up else kind_down in
                    let yc = py cl in
                    if bottom_px > yc then rect o r bx yc (bx +. Float.max bw ww) bottom_px kind
                | Volume_width ->
                    let kind = if cl >= op then kind_up else kind_down in
                    let vol = Column.raw src.v j in
                    (* 20% of the slot for the quietest bar in view, all of it
                       for the busiest. *)
                    let f =
                      if vol <> vol then 0.2
                      else if vmax > vmin then 0.2 +. (0.8 *. (vol -. vmin) /. (vmax -. vmin))
                      else 1.
                    in
                    let vw = Float.max ww (Float.floor (bw *. f)) in
                    let vw = if Float.rem (vw -. ww) 2. <> 0. then vw -. 1. else vw in
                    let vw = Float.max ww vw in
                    let vx = c -. Float.floor ((vw -. 1.) /. 2.) in
                    rect o r wx wt (wx +. ww) wb kind;
                    if vw > ww then rect o r vx bt (vx +. vw) bb kind
                | Body | Hidden ->
                    let kind = if cl >= op then kind_up else kind_down in
                    rect o r wx wt (wx +. ww) wb kind;
                    if not thin then rect o r bx bt (bx +. bw) bb kind
                | Hollow ->
                    (* Coloured against the previous close; hollow when rising. *)
                    let prev = if j > j_first then Column.raw src.c (j - 1) else op in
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
        let vtop = vmax *. 1.1 in
        o.f.vtop <- vtop;
        if vtop > 0. then begin
          let bottom = Float.round (volume.top +. volume.height) in
          let sv = volume.height /. vtop in
          for j = j0 to j1 do
            let vol = Column.raw src.v j in
            if vol > 0. then begin
              let op = Column.raw src.o j and cl = Column.raw src.c j in
              let kind = if cl >= op then kind_vol_up else kind_vol_down in
              let start = (j lsl k) - org in
              let c = column (Int.max 0 start) (Int.min (n - 1) (start + g - 1)) in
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
  if n > 1 then ensure o o.org (o.org + n) !k

(* Aggregated OHLCV of the group holding bar [i] at the last call's level,
   for crosshair readouts. *)
let level_of o k = if k = 0 then o.base else o.levels.(k)

let group_index o i =
  if i < 0 || i >= o.length then invalid_arg "Candles: invalid bar";
  let k = ref 0 in
  while 1 lsl !k < o.group do incr k done;
  (!k, (i + o.org) asr !k)

let group_open o i = let k, j = group_index o i in Column.raw (level_of o k).o j
let group_high o i = let k, j = group_index o i in Column.raw (level_of o k).h j
let group_low o i = let k, j = group_index o i in Column.raw (level_of o k).l j
let group_close o i = let k, j = group_index o i in Column.raw (level_of o k).c j
let group_volume o i = let k, j = group_index o i in Column.raw (level_of o k).v j
