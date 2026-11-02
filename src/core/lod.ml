(* Level-of-detail polyline extraction.

   Produces the pixel-space polyline for a series in a view. When the view
   holds more points than ~2 per pixel column, each column is reduced to at
   most four vertices (first, min, max, last: the M4 reduction), which is
   indistinguishable from drawing every point.

   Columns are bins pinned in data space: bin k holds the points with x in
   [k*w, (k+1)*w), w being the data width of one pixel. A bin's contents
   therefore don't depend on where the view is, only on w. Each bin's index
   range and y extrema are cached between calls, so:
   - panning at a fixed zoom only computes the bins scrolling into view,
   - appends/edits only recompute the bins they touched,
   - turning cached bins into pixels is a cheap linear pass.
   Zooming or resizing changes w and rebuilds the cache.

   Output is interleaved x,y in the rect's pixel units. A vertex whose x is
   [break] starts a new line (a gap in the data). Nothing allocates once the
   buffers have grown to their working size. *)

let break = 1e30

(* Float-only record: its fields are stored unboxed, so updating them every
   frame doesn't allocate (unlike float fields of a mixed record). *)
type bins = { mutable w : float; (* nan when empty *) mutable ka : float }

type out = {
  mutable pts : Float.Array.t;
  mutable n : int;  (* vertices *)
  mutable visible : int;  (* data points inside the view *)
  mutable reduced : bool;
  (* Bin cache. Bin j covers k = ka + j and indices [bnd.(j), bnd.(j+1)). *)
  mutable owner : Series.t;
  mutable org : int;  (* the owner's origin: history in front moves every index *)
  mutable ver : int;
  bin : bins;
  mutable nb : int;
  mutable bnd : int array;
  mutable lo : Float.Array.t;
  mutable hi : Float.Array.t;
  mutable bnd' : int array;  (* double buffers for the rebuild *)
  mutable lo' : Float.Array.t;
  mutable hi' : Float.Array.t;
  mutable reused : int;  (* bins copied from the cache at the last call *)
  mutable log : bool;  (* map y through View.log_y (log price scale) *)
}

let no_series = Series.create ()

let out () =
  {
    pts = Float.Array.create 8192; n = 0; visible = 0; reduced = false;
    owner = no_series; org = 0; ver = -1; bin = { w = nan; ka = 0. }; nb = 0;
    bnd = [||]; lo = Float.Array.create 0; hi = Float.Array.create 0;
    bnd' = [||]; lo' = Float.Array.create 0; hi' = Float.Array.create 0;
    reused = 0; log = false;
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
type key = { mutable v : float; mutable bw : float; mutable bka : float }

let key = { v = 0.; bw = 0.; bka = 0. }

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

let ensure_bins o nb =
  if Array.length o.bnd' < nb + 1 then begin
    let cap = nb + 1 + (nb / 2) in
    o.bnd' <- Array.make cap 0;
    o.lo' <- Float.Array.create cap;
    o.hi' <- Float.Array.create cap
  end

(* Bin width equal to the cached one up to float noise: panning moves x0 and
   x1 by the same amount, but their difference can wobble in the last bits. *)
let[@inline] same_width a b = Float.abs (a -. b) <= 1e-9 *. Float.abs b

(* Column width and first column come in through [key.bw] / [key.bka]. *)
let rebuild_bins o (s : Series.t) ~nb =
  let w = key.bw and ka = key.bka in
  let len = Series.length s and xs = Series.unsafe_xs s in
  let cached = o.owner == s && o.org = Series.origin s && same_width w o.bin.w in
  let w = if cached then o.bin.w else w in
  (* Cached bins whose range reaches the first edited index are stale. *)
  let stale_from = if cached then Series.min_edit_since s o.ver else 0 in
  ensure_bins o nb;
  let bnd = o.bnd' and lo = o.lo' and hi = o.hi' in
  let reused = ref 0 in
  for j = 0 to nb - 1 do
    let k = ka +. float_of_int j in
    let oj = if cached then int_of_float (k -. o.bin.ka) else -1 in
    if cached && k >= o.bin.ka && oj < o.nb && Array.unsafe_get o.bnd (oj + 1) < stale_from then begin
      Array.unsafe_set bnd j (Array.unsafe_get o.bnd oj);
      Array.unsafe_set bnd (j + 1) (Array.unsafe_get o.bnd (oj + 1));
      Float.Array.unsafe_set lo j (Float.Array.unsafe_get o.lo oj);
      Float.Array.unsafe_set hi j (Float.Array.unsafe_get o.hi oj);
      incr reused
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
  done;
  (* Swap buffers: the new bins become the cache. *)
  o.bnd' <- o.bnd; o.lo' <- o.lo; o.hi' <- o.hi;
  o.bnd <- bnd; o.lo <- lo; o.hi <- hi;
  o.owner <- s; o.org <- Series.origin s; o.ver <- Series.version s; o.bin.w <- w; o.bin.ka <- ka; o.nb <- nb;
  o.reused <- !reused

let compute (s : Series.t) (v : View.t) (r : View.rect) o =
  o.n <- 0;
  o.visible <- 0;
  o.reduced <- false;
  o.reused <- 0;
  let len = Series.length s in
  if len > 0 && r.width > 0. && v.x1 > v.x0 && v.y1 > v.y0 then begin
    let xs = Series.unsafe_xs s and ys = Series.unsafe_ys s in
    let sx = r.width /. (v.x1 -. v.x0) and sy = r.height /. (v.y1 -. v.y0) in
    let ox = r.left -. (v.x0 *. sx) and oy = r.top +. (v.y1 *. sy) in
    let i0 = Series.lower_bound s v.x0 0 len in
    let i1 = Series.upper_bound s v.x1 i0 len in
    o.visible <- i1 - i0;
    let cols = Float.ceil r.width in
    let reduce = float_of_int (i1 - i0) > 2. *. cols in
    (* Worst case: 4 vertices per bin (plus neighbours), or every point. *)
    let need = 2 * (if reduce then (4 * (int_of_float cols + 3)) + 2 else i1 - i0 + 2) in
    if need > Float.Array.length o.pts then o.pts <- Float.Array.create (need + (need / 2));
    let pts = o.pts in
    let n = ref 0 in
    let lg = o.log in
    let raw i =
      let k = 2 * !n and y = Column.get ys i in
      let y = if lg then View.log_y y else y in
      if Float.is_nan y then begin
        Float.Array.unsafe_set pts k break;
        Float.Array.unsafe_set pts (k + 1) 0.
      end
      else begin
        Float.Array.unsafe_set pts k (ox +. (Column.get xs i *. sx));
        Float.Array.unsafe_set pts (k + 1) (oy -. (y *. sy))
      end;
      incr n
    in
    if not reduce then
      for i = Int.max 0 (i0 - 1) to Int.min len (i1 + 1) - 1 do
        raw i
      done
    else begin
      o.reduced <- true;
      let w = (v.x1 -. v.x0) /. r.width in
      let w = if o.owner == s && same_width w o.bin.w then o.bin.w else w in
      let ka = Float.floor (v.x0 /. w) in
      let nb = int_of_float (Float.floor (v.x1 /. w) -. ka) + 1 in
      key.bw <- w;
      key.bka <- ka;
      rebuild_bins o s ~nb;
      let bnd = o.bnd and lo = o.lo and hi = o.hi in
      let first_i = Array.unsafe_get bnd 0 and last_i = Array.unsafe_get bnd nb in
      if first_i > 0 then raw (first_i - 1);
      for j = 0 to nb - 1 do
        let a = Array.unsafe_get bnd j and b = Array.unsafe_get bnd (j + 1) in
        let cnt = b - a in
        if cnt > 0 && cnt <= 3 then for m = a to b - 1 do raw m done
        else if cnt > 3 then begin
          let first = Column.get ys a and last = Column.get ys (b - 1) in
          let blo = Float.Array.unsafe_get lo j and bhi = Float.Array.unsafe_get hi j in
          let blo = if lg then View.log_y blo else blo and bhi = if lg then View.log_y bhi else bhi in
          raw a;
          if blo <= bhi then begin
            (* Visit the extremes in the direction of travel. *)
            let cx = ox +. ((o.bin.ka +. float_of_int j +. 0.5) *. w *. sx) in
            let kk = 2 * !n in
            let up = first <= last in
            Float.Array.unsafe_set pts kk cx;
            Float.Array.unsafe_set pts (kk + 1) (oy -. ((if up then blo else bhi) *. sy));
            Float.Array.unsafe_set pts (kk + 2) cx;
            Float.Array.unsafe_set pts (kk + 3) (oy -. ((if up then bhi else blo) *. sy));
            n := !n + 2
          end;
          raw (b - 1)
        end
      done;
      if last_i < len then raw last_i
    end;
    o.n <- !n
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

let compute_grouped (s : Series.t) (v : View.t) (r : View.rect) ~group ~origin o =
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
    let k = !k and g = Int.max 1 group in
    (* One group beyond each edge so the line runs off the plot. *)
    let i0 = Int.max 0 (int_of_float (Float.floor v.x0) - g) in
    let i1 = Int.min (len - 1) (int_of_float (Float.ceil v.x1) + g) in
    if i0 <= i1 then begin
      o.visible <- i1 - i0 + 1;
      let j0 = (i0 + origin) asr k and j1 = (i1 + origin) asr k in
      let need = 2 * ((4 * (j1 - j0 + 1)) + 2) in
      if need > Float.Array.length o.pts then o.pts <- Float.Array.create (need + (need / 2));
      for j = j0 to j1 do
        let start = (j lsl k) - origin in
        let first = Int.max 0 start and last = Int.min (len - 1) (start + g - 1) in
        let cx = gq.ox +. ((float_of_int (first + last) *. 0.5) *. gq.sx) in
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
let stepped o =
  let n = o.n in
  if n >= 2 then begin
    let need = 2 * ((2 * n) - 1) in
    if need > Float.Array.length o.pts then begin
      let a = Float.Array.create (need + (need / 2)) in
      Float.Array.blit o.pts 0 a 0 (2 * n);
      o.pts <- a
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
