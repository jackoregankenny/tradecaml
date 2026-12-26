(* Level-of-detail polyline extraction.

   Produces the pixel-space polyline for a series in a view. When the view
   holds more points than ~2 per pixel column, each column is reduced to at
   most four vertices (first, min, max, last: the M4 reduction), grouping
   bins by their centres rather than splitting them across pixels.

   Points are binned in data space: at level L, bin k holds the points with x
   in [k*2^L, (k+1)*2^L). The level is the largest whose bins are no wider
   than a pixel, so a pixel column holds one or two bins, which are merged
   as they are drawn. A bin's contents don't depend on the view, only on L,
   and bins are cached per level, so:
   - panning only computes the bins scrolling into view,
   - zooming keeps its bins until the pixel width crosses a power of two;
     then a coarser level is two finer bins merged, and a level seen
     recently (zooming back) is still cached,
   - appends/edits only recompute the bins they touched,
   - turning cached bins into pixels is a cheap linear pass.

   Output is interleaved x,y in the rect's pixel units. A vertex whose x is
   [break] starts a new line (a gap in the data). Nothing allocates once the
   buffers have grown to their working size.

   Array bounds: [levels] has [slots] entries. [ensure] reserves nb+1
   boundaries and nb extrema; bin spans stay in [0,nb], including the
   endpoint, and [copy_cached] intersects the old and new ranges. Bounds
   are ordered indices into the owner's equally long x and y columns.
   Each compute reserves two floats per possible vertex before writing:
   at most four vertices per column or group, plus the two neighbours. *)

let break = 1e30

(* Float-only record: its fields are stored unboxed, so updating them every
   frame doesn't allocate (unlike float fields of a mixed record). *)
type first = { mutable ka : float }

(* The cached bins of one level: bin j is k = ka + j and holds indices
   [bnd.(j), bnd.(j+1)). Extrema are only kept for bins of four or more
   points. *)
type level = {
  mutable lv : int;  (* min_int when empty *)
  mutable nb : int;
  mutable ver : int;  (* the series' version when built *)
  mutable used : int;  (* last use, for eviction *)
  mutable bnd : int array;
  mutable lo : Float.Array.t;
  mutable hi : Float.Array.t;
  k0 : first;
}

let level () =
  { lv = min_int; nb = 0; ver = -1; used = 0; bnd = [||]; lo = Float.Array.create 0;
    hi = Float.Array.create 0; k0 = { ka = 0. } }

(* Levels kept: the one drawn and those around it. *)
let slots = 4

type out = {
  mutable pts : Float.Array.t;
  mutable n : int;  (* vertices *)
  mutable visible : int;  (* data points inside the view *)
  mutable reduced : bool;
  mutable owner : Series.t;
  mutable org : int;  (* the owner's origin: history in front moves every index *)
  levels : level array;
  mutable spare : level;  (* the next level is built here, then swapped in *)
  mutable clock : int;
  mutable reused : int;  (* bins taken from the cache at the last call *)
  mutable log : bool;  (* map y through View.log_y (log price scale) *)
}

let no_series = Series.create ()

let out () =
  {
    pts = Float.Array.create 8192; n = 0; visible = 0; reduced = false;
    owner = no_series; org = 0; levels = Array.init slots (fun _ -> level ()); spare = level ();
    clock = 0; reused = 0; log = false;
  }

let set_log o b = o.log <- b
let points o = o.pts
let length o = o.n
let visible o = o.visible
let reduced o = o.reduced
let reused o = o.reused
let mm = Series.range ()

(* Search key in a float record: passing a bare float to a function that
   isn't inlined would box it. *)
type key = { mutable v : float; mutable bka : float }

let key = { v = 0.; bka = 0. }

(* First index in [lo, hi) with x >= key.v. *)
let search xs key lo hi =
  let lo = ref lo and hi = ref hi in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Column.get xs mid < key.v then lo := mid + 1 else hi := mid
  done;
  !lo

(* The same search, for a bin that probably ends about [hint] points after
   [lo], as uniformly spaced data does: probe there and gallop outwards. *)
let search_near xs key lo hi hint =
  let p = Int.min hi (lo + hint) in
  if p < hi && Column.get xs p < key.v then begin
    let a = ref (p + 1) and step = ref 1 in
    while !a + !step < hi && Column.get xs (!a + !step) < key.v do
      a := !a + !step + 1;
      step := 2 * !step
    done;
    search xs key !a (Int.min hi (!a + !step))
  end
  else begin
    let b = ref p and a = ref (p - 1) and step = ref 1 in
    while !a >= lo && Column.get xs !a >= key.v do
      b := !a;
      a := !a - !step;
      step := 2 * !step
    done;
    search xs key (Int.max lo (!a + 1)) !b
  end

let ensure (l : level) nb =
  if Array.length l.bnd < nb + 1 then begin
    let cap = nb + 1 + (nb / 2) in
    l.bnd <- Grow.ints cap;
    l.lo <- Grow.floats cap;
    l.hi <- Grow.floats cap
  end

(* The level for [w] data units per pixel: the largest L with 2^L <= w. *)
let level_of w =
  let w = Float_u.to_float w in
  let l = int_of_float (Float.floor (Float.log2 w)) in
  if Float.ldexp 1. l > w then l - 1 else if Float.ldexp 1. (l + 1) <= w then l + 1 else l

let find o lv =
  let r = ref (-1) in
  for i = 0 to slots - 1 do
    if (Array.unsafe_get o.levels i).lv = lv then r := i
  done;
  !r

(* Running extrema of y, raw (before any log mapping). *)
type acc = { mutable alo : float; mutable ahi : float }

let acc = { alo = infinity; ahi = neg_infinity }

let[@inline] acc_reset () =
  acc.alo <- infinity;
  acc.ahi <- neg_infinity

(* Fold bin j of [l], [cnt] points from index [a], into [acc]. *)
let[@inline] fold_bin ys (l : level) j a cnt =
  if cnt > 3 then begin
    let lo = Float.Array.unsafe_get l.lo j and hi = Float.Array.unsafe_get l.hi j in
    if lo < acc.alo then acc.alo <- lo;
    if hi > acc.ahi then acc.ahi <- hi
  end
  else
    for m = a to a + cnt - 1 do
      let y = Column.get ys m in
      if y < acc.alo then acc.alo <- y;
      if y > acc.ahi then acc.ahi <- y
    done

(* Bins j in [j0, j1) of the level being built, copied from the cache. *)
type span = { mutable j0 : int; mutable j1 : int }

let span = { j0 = 0; j1 = 0 }

(* Copy the cached bins of the same level that are in view and still valid
   (their indices below [stale]) into [dst], in one go, setting [span].
   Bins' ranges grow with j, so the stale ones are at the end. Positions are
   compared as floats, so that a far pan can't wrap around a 32-bit int
   under js_of_ocaml. *)
let[@zero_alloc] copy_cached (same : level) stale (dst : level) nb =
  span.j0 <- 0;
  span.j1 <- 0;
  let d = same.k0.ka -. key.bka in
  let a = Float.max 0. d and b = Float.min (float_of_int nb) (d +. float_of_int same.nb) in
  if a < b then begin
    let a = int_of_float a and b = ref (int_of_float b) in
    let oa = int_of_float (float_of_int a -. d) in
    while !b > a && Array.unsafe_get same.bnd (oa + !b - a) >= stale do decr b done;
    if !b > a then begin
      Grow.blit_ints same.bnd oa dst.bnd a (!b - a + 1);
      Float.Array.blit same.lo oa dst.lo a (!b - a);
      Float.Array.blit same.hi oa dst.hi a (!b - a);
      span.j0 <- a;
      span.j1 <- !b
    end
  end

(* The other bins of [dst] (level [lv], from [key.bka]): two bins of the
   next finer level merged when [f] has them and their indices are below
   [stale] (min_int when there's no such level), else computed. Returns the
   number merged. *)
let[@zero_alloc] fill (s : Series.t) (dst : level) ~lv ~nb (f : level) stale =
  let w = Float.ldexp 1. lv and ka = key.bka in
  let len = Series.length s and xs = Series.unsafe_xs s and ys = Series.unsafe_ys s in
  let bnd = dst.bnd and lo = dst.lo and hi = dst.hi in
  let merged = ref 0 in
  for j = 0 to nb - 1 do
    if j < span.j0 || j >= span.j1 then begin
      let k = ka +. float_of_int j in
      let c = (2. *. k) -. f.k0.ka in
      if stale > min_int && c >= 0. && c +. 1. < float_of_int f.nb
         && Array.unsafe_get f.bnd (int_of_float c + 2) < stale
      then begin
        let c = int_of_float c in
        let a = Array.unsafe_get f.bnd c and m = Array.unsafe_get f.bnd (c + 1) in
        let b = Array.unsafe_get f.bnd (c + 2) in
        Array.unsafe_set bnd j a;
        Array.unsafe_set bnd (j + 1) b;
        if b - a > 3 then begin
          acc_reset ();
          if m > a then fold_bin ys f c a (m - a);
          if b > m then fold_bin ys f (c + 1) m (b - m);
          Float.Array.unsafe_set lo j acc.alo;
          Float.Array.unsafe_set hi j acc.ahi
        end;
        incr merged
      end
      else begin
        let start =
          if j = 0 then begin
            key.v <- k *. w;
            search xs key 0 len
          end
          else Array.unsafe_get bnd j
        in
        key.v <- (k +. 1.) *. w;
        let hint = if j = 0 then 1 else start - Array.unsafe_get bnd (j - 1) in
        let stop = search_near xs key start len hint in
        Array.unsafe_set bnd j start;
        Array.unsafe_set bnd (j + 1) stop;
        (* Extrema are only used for bins of four or more points. *)
        if stop - start > 3 then begin
          Series.minmax s start stop mm;
          Float.Array.unsafe_set lo j mm.lo;
          Float.Array.unsafe_set hi j mm.hi
        end
      end
    end
  done;
  !merged

(* Bins [ka, ka + nb) of level [lv] (ka comes in through [key.bka]): this
   level's cached bins where they're still valid, then two bins of the next
   finer level merged, else computed. The result replaces this level's old
   bins in the cache, or else the least recently used level. *)
let[@zero_alloc] build o (s : Series.t) ~lv ~nb =
  let si = find o lv and fi = find o (lv - 1) in
  (* Cached bins whose range reaches the first edited index are stale. *)
  let s_stale = if si >= 0 then Series.min_edit_since s o.levels.(si).ver else min_int in
  o.clock <- o.clock + 1;
  if si >= 0 && o.levels.(si).k0.ka = key.bka && o.levels.(si).nb = nb && s_stale = max_int then begin
    (* Nothing moved or changed. *)
    let l = o.levels.(si) in
    l.used <- o.clock;
    o.reused <- nb;
    l
  end
  else begin
    let dst = o.spare in
    ensure dst nb;
    if si >= 0 then copy_cached o.levels.(si) s_stale dst nb
    else begin
      span.j0 <- 0;
      span.j1 <- 0
    end;
    let fine = if fi >= 0 then o.levels.(fi) else dst in
    let f_stale = if fi >= 0 then Series.min_edit_since s fine.ver else min_int in
    let merged = fill s dst ~lv ~nb fine f_stale in
    dst.lv <- lv;
    dst.nb <- nb;
    dst.ver <- Series.version s;
    dst.k0.ka <- key.bka;
    dst.used <- o.clock;
    let slot =
      if si >= 0 then si
      else begin
        let r = ref 0 in
        for i = 1 to slots - 1 do
          if o.levels.(i).used < o.levels.(!r).used then r := i
        done;
        !r
      end
    in
    o.spare <- o.levels.(slot);
    o.levels.(slot) <- dst;
    o.reused <- span.j1 - span.j0 + merged;
    dst
  end

(* Per-frame pixel mapping, float-only so it isn't boxed: x px = ox + (x - x0) * sx,
   y px = oy - y * sy. *)
type map = { mutable x0 : float; mutable ox : float; mutable sx : float; mutable oy : float; mutable sy : float }

let pm = { x0 = 0.; ox = 0.; sx = 0.; oy = 0.; sy = 0. }

(* Point i, whose y is [y], as a vertex. *)
let[@inline] raw_y o xs i y =
  let k = 2 * o.n in
  let y = if o.log then View.log_y y else y in
  if Float.is_nan y then begin
    Float.Array.unsafe_set o.pts k break;
    Float.Array.unsafe_set o.pts (k + 1) 0.
  end
  else begin
    Float.Array.unsafe_set o.pts k (pm.ox +. ((Column.get xs i -. pm.x0) *. pm.sx));
    Float.Array.unsafe_set o.pts (k + 1) (pm.oy -. (y *. pm.sy))
  end;
  o.n <- o.n + 1

let[@inline] raw o xs ys i = raw_y o xs i (Column.get ys i)

(* The column's extremes ([acc], raw) at its centre, in the direction of
   travel. *)
let[@inline] extremes o centre up =
  let x = Float_u.to_float centre in
  if acc.alo <= acc.ahi then begin
    let lo = if o.log then View.log_y acc.alo else acc.alo in
    let hi = if o.log then View.log_y acc.ahi else acc.ahi in
    let a = if up then lo else hi and b = if up then hi else lo in
    let k = 2 * o.n in
    Float.Array.unsafe_set o.pts k x;
    Float.Array.unsafe_set o.pts (k + 1) (pm.oy -. (a *. pm.sy));
    Float.Array.unsafe_set o.pts (k + 2) x;
    Float.Array.unsafe_set o.pts (k + 3) (pm.oy -. (b *. pm.sy));
    if o.log && acc.alo <= 0. then begin
      if Float.is_nan a then (Float.Array.unsafe_set o.pts k break; Float.Array.unsafe_set o.pts (k + 1) 0.);
      if Float.is_nan b then (Float.Array.unsafe_set o.pts (k + 2) break; Float.Array.unsafe_set o.pts (k + 3) 0.)
    end;
    o.n <- o.n + 2
  end

(* One pixel column holding bins [j, j2) of [l], points [a, b): its points
   if three or fewer, else first, extremes, last. A column of one large bin,
   the usual case, takes its extremes as they are. *)
let column o xs ys (l : level) j j2 a b centre =
  if b - a <= 3 then for m = a to b - 1 do raw o xs ys m done
  else begin
    let first = Column.get ys a and last = Column.get ys (b - 1) in
    raw_y o xs a first;
    if j = j2 then begin
      (* The cache is view-independent. A clipped edge needs its own extrema. *)
      Series.minmax o.owner a b mm;
      acc.alo <- mm.lo;
      acc.ahi <- mm.hi
    end
    else if j2 = j + 1 then begin
      acc.alo <- Float.Array.unsafe_get l.lo j;
      acc.ahi <- Float.Array.unsafe_get l.hi j
    end
    else begin
      acc_reset ();
      for i = j to j2 - 1 do
        let p = Array.unsafe_get l.bnd i and q = Array.unsafe_get l.bnd (i + 1) in
        fold_bin ys l i p (q - p)
      done
    end;
    extremes o centre (first <= last);
    raw_y o xs (b - 1) last
  end

(* When adding one to a bin number loses precision, group directly by
   screen column. An empty bin span tells [column] to query the pyramid. *)
let direct o xs ys i0 i1 =
  let a = ref i0 in
  while !a < i1 do
    let x = Float.floor (pm.ox +. ((Column.get xs !a -. pm.x0) *. pm.sx)) in
    let b = ref (!a + 1) in
    while !b < i1 && pm.ox +. ((Column.get xs !b -. pm.x0) *. pm.sx) < x +. 1. do incr b done;
    column o xs ys o.spare 0 0 !a !b (Float_u.of_float (x +. 0.5));
    a := !b
  done

let[@zero_alloc] compute (s : Series.t) (v : View.t) (r : View.rect) o =
  o.n <- 0;
  o.visible <- 0;
  o.reduced <- false;
  o.reused <- 0;
  let len = Series.length s in
  let width = (v.x1 -. v.x0) /. r.width in
  if len > 0 && r.width > 0. && v.x1 > v.x0 && v.y1 > v.y0
     && Float.is_finite width && width > 0. && Float.is_finite (r.width /. (v.x1 -. v.x0))
     && Float.abs r.left < 0x1p51 then begin
    let xs = Series.unsafe_xs s and ys = Series.unsafe_ys s in
    pm.sx <- r.width /. (v.x1 -. v.x0);
    pm.sy <- r.height /. (v.y1 -. v.y0);
    pm.x0 <- v.x0;
    pm.ox <- r.left;
    pm.oy <- r.top +. (v.y1 *. pm.sy);
    let i0 = Series.lower_bound s (Float_u.of_float v.x0) 0 len in
    let i1 = Series.upper_bound s (Float_u.of_float v.x1) i0 len in
    o.visible <- i1 - i0;
    let cols = Float.ceil r.width in
    let reduce = float_of_int (i1 - i0) > 2. *. cols in
    (* Worst case: 4 vertices per pixel column (plus neighbours), or every point. *)
    let need = 2 * (if reduce then (4 * (int_of_float cols + 3)) + 2 else i1 - i0 + 2) in
    if need > Float.Array.length o.pts then o.pts <- Grow.floats (need + (need / 2));
    if not reduce then begin
      (* Every point, with the count and buffer kept local so the loop
         doesn't store to [o] (which keeps the columns' fields in registers). *)
      let pts = o.pts and lg = o.log and n = ref 0 in
      for i = Int.max 0 (i0 - 1) to Int.min len (i1 + 1) - 1 do
        let k = 2 * !n and y = Column.get ys i in
        let y = if lg then View.log_y y else y in
        if Float.is_nan y then begin
          Float.Array.unsafe_set pts k break;
          Float.Array.unsafe_set pts (k + 1) 0.
        end
        else begin
          Float.Array.unsafe_set pts k (pm.ox +. ((Column.get xs i -. pm.x0) *. pm.sx));
          Float.Array.unsafe_set pts (k + 1) (pm.oy -. (y *. pm.sy))
        end;
        incr n
      done;
      o.n <- !n
    end
    else begin
      o.reduced <- true;
      if not (o.owner == s && o.org = Series.origin s) then begin
        for i = 0 to slots - 1 do
          (Array.unsafe_get o.levels i).lv <- min_int
        done;
        o.owner <- s;
        o.org <- Series.origin s
      end;
      if i0 > 0 then raw o xs ys (i0 - 1);
      let lv = level_of (Float_u.of_float width) in
      let w = Float.ldexp 1. lv in
      let ka = Float.floor (v.x0 /. w) in
      let kb = Float.floor (v.x1 /. w) in
      if not (ka > -0x1p52 && kb < 0x1p52) then direct o xs ys i0 i1
      else begin
        let nb = int_of_float (kb -. ka) + 1 in
        key.bka <- ka;
        let l = build o s ~lv ~nb in
        let bnd = l.bnd in
        (* Bins are one or two to a pixel column: draw each column's bins as
           one, the column being the one holding the bin's centre. *)
        let ws = w *. pm.sx and c0 = pm.ox +. ((((ka +. 0.5) *. w) -. pm.x0) *. pm.sx) in
        let next = ref 0 in
        while !next < nb do
          let j = !next in
          incr next;
          let a = Array.unsafe_get bnd j in
          if Array.unsafe_get bnd !next <> a then begin
            let x = Float.floor (c0 +. (float_of_int j *. ws)) in
            let e = x +. 1. in
            while !next < nb && c0 +. (float_of_int !next *. ws) < e do incr next done;
            let b = Array.unsafe_get bnd !next and centre = Float_u.of_float (x +. 0.5) in
            (* Only clipped columns need new extrema. Pass an empty bin
               span for those, as in [direct], and reuse whole bins as-is. *)
            if a < i0 || b > i1 then column o xs ys l 0 0 (Int.max i0 a) (Int.min i1 b) centre
            else column o xs ys l j !next a b centre
          end
        done;
      end;
      if i1 < len then raw o xs ys i1
    end
  end

(* ---- Indexed series in step with candles ----

   For a series whose x is its bar index, drawn under candles merged in
   groups of [group] bars: one first/min/max/last stroke per group at the
   candle's centre. [origin] is the bars' (Bars.origin), which the groups
   are pinned to. At most four vertices per candle, extrema from the
   pyramid, nothing to cache: a frame costs O(visible groups * log group). *)

type gq = { mutable ox : float; mutable sx : float; mutable oy : float; mutable sy : float }

let gq = { ox = 0.; sx = 0.; oy = 0.; sy = 0. }

let[@inline] gap o =
  let k = 2 * o.n in
  Float.Array.unsafe_set o.pts k break;
  Float.Array.unsafe_set o.pts (k + 1) 0.;
  o.n <- o.n + 1

(* A vertex at data y (raw: transformed here on a log scale). *)
let[@inline] vert o x y =
  let y = if o.log then View.log_y y else y in
  if y <> y then gap o
  else begin
    let k = 2 * o.n in
    Float.Array.unsafe_set o.pts k x;
    Float.Array.unsafe_set o.pts (k + 1) (gq.oy -. (y *. gq.sy));
    o.n <- o.n + 1
  end

let[@zero_alloc] compute_grouped (s : Series.t) (v : View.t) (r : View.rect) ~group ~origin o =
  if group <= 0 || group land (group - 1) <> 0 then invalid_arg "Lod.compute_grouped: group";
  o.n <- 0;
  o.visible <- 0;
  o.reduced <- group > 1;
  o.reused <- 0;
  let len = Series.length s in
  if len > 0 && r.width > 0. && v.x1 > v.x0 && v.y1 > v.y0 then begin
    let ys = Series.unsafe_ys s in
    gq.sx <- r.width /. (v.x1 -. v.x0);
    gq.sy <- r.height /. (v.y1 -. v.y0);
    gq.ox <- r.left -. (v.x0 *. gq.sx);
    gq.oy <- r.top +. (v.y1 *. gq.sy);
    let k = ref 0 in
    while 1 lsl !k < group do incr k done;
    let k = !k and g = group in
    (* Only the phase matters. A nonpositive offset keeps i + origin in range. *)
    let origin = -((-origin) land (g - 1)) in
    (* Include a group beyond each edge, clipping before converting to int. *)
    let left = Float.floor v.x0 -. float_of_int g and right = Float.ceil v.x1 +. float_of_int g in
    let i0 = if left >= float_of_int len then len else if left <= 0. then 0 else int_of_float left in
    let i1 = if right < 0. then -1 else if right >= float_of_int len then len - 1 else int_of_float right in
    if i0 <= i1 then begin
      o.visible <- i1 - i0 + 1;
      let j0 = (i0 + origin) asr k and j1 = (i1 + origin) asr k in
      let need = 2 * ((4 * (j1 - j0 + 1)) + 2) in
      if need > Float.Array.length o.pts then o.pts <- Grow.floats (need + (need / 2));
      for j = j0 to j1 do
        let start = (j lsl k) - origin in
        let first = Int.max 0 start and last = if start > len - g then len - 1 else start + g - 1 in
        let cx = gq.ox +. (((float_of_int first +. float_of_int last) *. 0.5) *. gq.sx) in
        if g = 1 then begin
          let y = Column.get ys first in
          if y = y then vert o cx y else gap o
        end
        else begin
          Series.minmax_group s start k mm;
          if mm.lo > mm.hi then gap o
          else begin
            let fy = Column.get ys first and ly = Column.get ys last in
            if fy = fy then vert o cx fy;
            if fy <= ly || fy <> fy then (vert o cx mm.lo; vert o cx mm.hi)
            else (vert o cx mm.hi; vert o cx mm.lo);
            if ly = ly then vert o cx ly
          end
        end
      done
    end
  end

(* ---- Step line ----

   Turn the polyline into steps: each vertex holds its y until the next
   one's x, where it jumps. Gaps stay gaps. *)
let[@zero_alloc] stepped o =
  let n = o.n in
  if n >= 2 then begin
    let need = 2 * ((2 * n) - 1) in
    if need > Float.Array.length o.pts then begin
      o.pts <- Grow.floats_keep o.pts (2 * n) (need + (need / 2))
    end;
    let p = o.pts in
    (* Back to front, so nothing is overwritten before it's read. *)
    let w = ref ((2 * n) - 2) in
    for i = n - 1 downto 1 do
      let x = Float.Array.unsafe_get p (2 * i) and y = Float.Array.unsafe_get p ((2 * i) + 1) in
      let px = Float.Array.unsafe_get p (2 * (i - 1)) and py = Float.Array.unsafe_get p ((2 * (i - 1)) + 1) in
      Float.Array.unsafe_set p (2 * !w) x;
      Float.Array.unsafe_set p ((2 * !w) + 1) y;
      decr w;
      if x < break && px < break then begin
        Float.Array.unsafe_set p (2 * !w) x;
        Float.Array.unsafe_set p ((2 * !w) + 1) py;
        decr w
      end
    done;
    (* The first vertex stays; close the hole left by gaps. *)
    let first = !w in
    if first > 0 then begin
      Float.Array.blit p (2 * (first + 1)) p 2 (2 * ((2 * n) - 2 - first));
      o.n <- (2 * n) - 1 - first
    end
    else o.n <- (2 * n) - 1
  end
