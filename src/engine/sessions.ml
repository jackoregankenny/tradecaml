(* Per-session profiles: a volume profile (SVP) or a time-price-opportunity
   profile (TPO) for every session in view, each drawn inside its session.

   Sessions are UTC days for intraday bars, Monday weeks for bars of a few
   hours to a day, and four-week blocks above that. TPO splits each session
   into periods (30 minutes of a day, days of a week, weeks of a block) and
   counts, per price row, the periods whose range touched it.

   An SVP spreads each bar's volume over its range, so a session costs its
   bars; finished sessions are cached (keyed by session, row step and the
   bars' edits), so a frame only recomputes the forming one. TPO only needs
   each period's high and low, which the bars' pyramids give in O(log n), so
   it's computed per frame.

   Rows are a nice price step, as in Profile. Output is rectangles in
   Candles' layout. SVP rows are shaded by how busy they are, along the
   theme's gradient; TPO blocks by time, from the session's first period to
   its last, which reads as the session's path through prices. *)

type mode = Volume | Tpo

type entry = {
  mutable id : int;  (* cache slot, or min_int when empty *)
  mutable step : float;
  mutable first : int;  (* physical bar positions [first, last) *)
  mutable last : int;
  mutable k0 : int;  (* row of index 0 *)
  mutable rows : int;
  mutable up : Float.Array.t;
  mutable down : Float.Array.t;
  mutable poc : int;
  mutable va_lo : int;
  mutable va_hi : int;
}

let slots = 256

type out = {
  mutable rects : Float.Array.t;
  mutable n : int;
  mutable active : bool;
  cache : entry array;
  live : entry;  (* the forming session, rebuilt every frame *)
  mutable owner : Bars.t;
  mutable ver : int;
  mutable org : int;
  mutable counts : Float.Array.t;  (* TPO scratch, per row *)
  mutable zeros : Float.Array.t;
  mutable fill : Float.Array.t;
  mutable drawn : int;  (* sessions drawn at the last call *)
}

let new_entry () =
  { id = min_int; step = nan; first = 0; last = 0; k0 = 0; rows = 0; up = Float.Array.create 0;
    down = Float.Array.create 0; poc = -1; va_lo = 0; va_hi = -1 }

let no_bars = Bars.create ()

let out () =
  { rects = Float.Array.create 4096; n = 0; active = false; cache = Array.init slots (fun _ -> new_entry ()); live = new_entry ();
    owner = no_bars; ver = -1; org = 0; counts = Float.Array.create 64; zeros = Float.Array.create 64;
    fill = Float.Array.create 64; drawn = 0 }

let rects o = o.rects
let length o = o.n
let active o = o.active
let drawn o = o.drawn

(* ---- Sessions ---- *)

let day = 86400.
let monday = 4. *. day  (* 1970-01-05 was a Monday *)

(* Session and TPO period lengths in seconds for bars [spacing] apart. *)
type lengths = { mutable session : float; mutable period : float; mutable offset : float }

let len = { session = day; period = 1800.; offset = 0. }

let choose_lengths bars =
  let n = Bars.length bars in
  let spacing =
    let t = Bars.unsafe_time bars in
    if n < 2 then 60. else (Column.get t (n - 1) -. Column.get t 0) /. float_of_int (n - 1)
  in
  if spacing < 3. *. 3600. then (len.session <- day; len.period <- 1800.; len.offset <- 0.)
  else if spacing < 2. *. day then (len.session <- 7. *. day; len.period <- day; len.offset <- monday)
  else (len.session <- 28. *. day; len.period <- 7. *. day; len.offset <- monday)

(* Keep the full day number in a float. Only the cache slot wraps, not
   the session start or its successor, even past 2^31 UTC days. *)
let[@inline] session_id t = Float.floor ((t -. len.offset) /. len.session)
let[@inline] cache_id id = int_of_float (Float.rem id (float_of_int slots)) land (slots - 1)
let[@inline] session_start id = (id *. len.session) +. len.offset

(* ---- Volume per row, as in Profile ---- *)

let ensure a n = if Float.Array.length a >= n then a else Grow.floats (n + (n / 2) + 16)

let[@inline] row_of step p =
  let q = Float.floor (p /. step) in
  if not (Float.abs q < float_of_int max_int) then invalid_arg "Sessions: price row outside grid";
  int_of_float q

(* Leave room for two rectangles per row and the growth margin. *)
let row_count k0 k1 =
  if float_of_int k1 -. float_of_int k0 >= float_of_int (max_int / 16) then
    invalid_arg "Sessions: too many price rows";
  k1 - k0 + 1

let range = Pyramid.range ()

(* Both binary searches return indices in [0,length]. Internal slices
   come from those searches, public slices are checked below. For every
   finite bar with low <= high, range.lo <= low <= high <= range.hi,
   so a..b lie in the two row arrays of length at least k1-k0+1. *)
(* Build an entry for logical bars [i, j) at [step]. *)
let build e bars ~id ~step i j =
  let org = Bars.origin bars in
  Bars.price_range bars i j range;
  e.id <- id;
  e.step <- step;
  e.first <- i + org;
  e.last <- j + org;
  if range.lo > range.hi then (e.rows <- 0; e.poc <- -1)
  else begin
    let k0 = row_of step range.lo and k1 = row_of step range.hi in
    let rows = row_count k0 k1 in
    e.k0 <- k0;
    e.rows <- rows;
    e.up <- ensure e.up rows;
    e.down <- ensure e.down rows;
    Float.Array.fill e.up 0 rows 0.;
    Float.Array.fill e.down 0 rows 0.;
    let hc = Bars.unsafe_high bars and lc = Bars.unsafe_low bars and vc = Bars.unsafe_volume bars in
    let oc = Bars.unsafe_open bars and cc = Bars.unsafe_close bars in
    for m = i to j - 1 do
      let lo = Column.get lc m and hi = Column.get hc m and vol = Column.get vc m in
      if vol > 0. && lo = lo && hi = hi && hi >= lo then begin
        let col = if Column.get cc m >= Column.get oc m then e.up else e.down in
        let a = row_of step lo - k0 and b = row_of step hi - k0 in
        if a = b then Float.Array.unsafe_set col a (Float.Array.unsafe_get col a +. vol)
        else
          for k = a to b do
            let top = Float.min hi (float_of_int (k + k0 + 1) *. step)
            and bot = Float.max lo (float_of_int (k + k0) *. step) in
            if top > bot then
              Float.Array.unsafe_set col k (Float.Array.unsafe_get col k +. (vol *. (top -. bot) /. (hi -. lo)))
          done
      end
    done;
    Profile.value_area e.up e.down rows;
    e.poc <- Profile.va.poc;
    e.va_lo <- Profile.va.lo;
    e.va_hi <- Profile.va.hi
  end

(* Drop cached sessions the bars' changes reach. *)
let invalidate o bars =
  let org = Bars.origin bars in
  if o.owner != bars then for k = 0 to slots - 1 do o.cache.(k).id <- min_int done
  else begin
    let e = Bars.min_edit_since bars o.ver in
    let edited = if e = max_int then max_int else e + org in
    for k = 0 to slots - 1 do
      let c = o.cache.(k) in
      (* An edit at or before its end, or history arriving next to it. *)
      if c.id <> min_int && (c.last > edited || (org < o.org && c.first = o.org)) then c.id <- min_int
    done
  end;
  o.owner <- bars;
  o.ver <- Bars.version bars;
  o.org <- org

let lookup o bars ~id ~step i j =
  let e = o.cache.(id land (slots - 1)) in
  let org = Bars.origin bars in
  if not (e.id = id && Float.equal e.step step && e.first = i + org && e.last = j + org) then
    build e bars ~id ~step i j;
  e

(* ---- Drawing ---- *)

(* Floats for the frame and the session being drawn: passing them as
   arguments would box them. *)
type geo = { mutable top : float; mutable y1 : float; mutable sy : float; mutable lg : float;
             mutable left : float; mutable x0 : float; mutable sx : float; mutable step : float;
             mutable sx0 : float; mutable sx1 : float; mutable line : float; mutable target : float }

let geo = { top = 0.; y1 = 0.; sy = 0.; lg = 0.; left = 0.; x0 = 0.; sx = 0.; step = 0.; sx0 = 0.;
            sx1 = 0.; line = 0.; target = 0. }

(* First bar at or after time [geo.target]. *)
let at_target bars =
  let times = Bars.unsafe_time bars in
  let lo = ref 0 and hi = ref (Bars.length bars) in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Column.get times mid < geo.target then lo := mid + 1 else hi := mid
  done;
  !lo

let[@inline] period_end bars start p =
  geo.target <- start +. (float_of_int (p + 1) *. len.period);
  at_target bars

let[@inline] py p =
  let y = if geo.lg > 0. then View.log_y p else p in
  Float.round (geo.top +. ((geo.y1 -. y) *. geo.sy))

let[@inline] px i = Float.round (geo.left +. ((float_of_int i -. 0.5 -. geo.x0) *. geo.sx))

(* Before emit, reserve one separator, two sides per SVP row plus
   its POC, or exactly the current period's TPO blocks and a POC. *)
let reserve o extra =
  if extra < 0 || extra > max_int / Candles.stride - o.n then invalid_arg "Sessions: too many rectangles";
  let need = (o.n + extra) * Candles.stride in
  if need > Float.Array.length o.rects then begin
    o.rects <- Grow.floats_keep o.rects (o.n * Candles.stride) (need + (need / 2))
  end

let[@inline] emit o x0 y0 x1 y1 kind =
  let p = o.n * Candles.stride in
  Float.Array.unsafe_set o.rects p x0;
  Float.Array.unsafe_set o.rects (p + 1) y0;
  Float.Array.unsafe_set o.rects (p + 2) x1;
  Float.Array.unsafe_set o.rects (p + 3) y1;
  Float.Array.unsafe_set o.rects (p + 4) kind;
  o.n <- o.n + 1

(* Rows k (absolute) span pixels [row_top k, row_bottom k), with a hairline
   gap once they're tall enough. *)
let[@inline] row_top step k = py (float_of_int (k + 1) *. step)

let[@inline] row_bottom step k =
  let t = row_top step k and b = py (float_of_int k *. step) in
  let b = if b -. t >= 4. then b -. 1. else b in
  if b -. t < 1. then t +. 1. else b

let draw_volume o (e : entry) =
  let x0 = geo.sx0 and x1 = geo.sx1 and line = geo.line in
  if e.rows > 0 && e.poc >= 0 then begin
    let peak = Float.Array.get e.up e.poc +. Float.Array.get e.down e.poc in
    let width = Float.max 2. ((x1 -. x0) *. 0.5) in
    let scale = width /. peak in
    reserve o (2 * e.rows + 2);
    for k = 0 to e.rows - 1 do
      let u = Float.Array.unsafe_get e.up k and d = Float.Array.unsafe_get e.down k in
      if u +. d > 0. then begin
        let y0 = row_top e.step (k + e.k0) and y1 = row_bottom e.step (k + e.k0) in
        let inside = k >= e.va_lo && k <= e.va_hi in
        (* Rising volume in the gradient's cool half, falling in its warm
           half, brighter the busier the row. *)
        let heat = (u +. d) /. peak in
        let wu = Float.round (u *. scale) and wd = Float.round (d *. scale) in
        if wu > 0. then emit o x0 y0 (x0 +. wu) y1 (Profile.kind_ramp (if inside then Profile.ramp_soft else Profile.ramp_whisper) (0.05 +. (0.3 *. heat)));
        if wd > 0. then emit o (x0 +. wu) y0 (x0 +. wu +. wd) y1 (Profile.kind_ramp (if inside then Profile.ramp_soft else Profile.ramp_whisper) (0.65 +. (0.35 *. heat)))
      end
    done;
    let y = Float.round ((row_top e.step (e.poc + e.k0) +. py (float_of_int (e.poc + e.k0) *. e.step)) /. 2.) in
    emit o x0 y x1 (y +. line) Profile.kind_poc
  end

(* TPO of logical bars [i, j): periods' ranges into rows, then blocks in
   period order from the session's left edge. *)
let draw_tpo o bars ~(id : float#) i j =
  let step = geo.step and x0 = geo.sx0 and x1 = geo.sx1 and line = geo.line in
  Bars.price_range bars i j range;
  if range.lo <= range.hi then begin
    let k0 = row_of step range.lo and k1 = row_of step range.hi in
    let rows = row_count k0 k1 in
    o.counts <- ensure o.counts rows;
    o.zeros <- ensure o.zeros rows;
    o.fill <- ensure o.fill rows;
    Float.Array.fill o.counts 0 rows 0.;
    Float.Array.fill o.zeros 0 rows 0.;
    Float.Array.fill o.fill 0 rows 0.;
    let start = session_start (Float_u.to_float id) in
    let periods = int_of_float (Float.ceil (len.session /. len.period)) in
    (* Pass 1: counts per row. *)
    let a = ref i in
    for p = 0 to periods - 1 do
      let b = Int.min j (period_end bars start p) in
      if !a < b then begin
        Bars.price_range bars !a b range;
        if range.lo <= range.hi then
          for k = row_of step range.lo - k0 to row_of step range.hi - k0 do
            Float.Array.set o.counts k (Float.Array.get o.counts k +. 1.)
          done
      end;
      a := Int.max !a b
    done;
    Profile.value_area o.counts o.zeros rows;
    let poc = Profile.va.poc and va_lo = Profile.va.lo and va_hi = Profile.va.hi in
    let most = if poc >= 0 then Float.Array.get o.counts poc else 1. in
    let bw = Float.max 1. (Float.min (Float.floor ((x1 -. x0) *. 0.9 /. most)) (row_bottom step k0 -. row_top step k0)) in
    let gap = if bw >= 4. then 1. else 0. in
    (* Pass 2: blocks, coloured by period. *)
    let a = ref i in
    for p = 0 to periods - 1 do
      let b = Int.min j (period_end bars start p) in
      if !a < b then begin
        Bars.price_range bars !a b range;
        if range.lo <= range.hi then begin
          let ka = row_of step range.lo - k0 and kb = row_of step range.hi - k0 in
          reserve o (kb - ka + 1);
          let t = if periods > 1 then float_of_int p /. float_of_int (periods - 1) else 0. in
          for k = ka to kb do
            let slot = Float.Array.get o.fill k in
            Float.Array.set o.fill k (slot +. 1.);
            let x = x0 +. (slot *. bw) in
            let inside = k >= va_lo && k <= va_hi in
            emit o x (row_top step (k + k0)) (x +. bw -. gap) (row_bottom step (k + k0)) (Profile.kind_ramp (if inside then Profile.ramp_strong else Profile.ramp_faint) t)
          done
        end
      end;
      a := Int.max !a b
    done;
    if poc >= 0 then begin
      reserve o 1;
      let y = Float.round ((row_top step (poc + k0) +. py (float_of_int (poc + k0) *. step)) /. 2.) in
      emit o x0 y x1 (y +. line) Profile.kind_poc
    end
  end

(* Profiles for every session overlapping the view, when sessions are at
   least [min_px] wide; otherwise nothing ([active] false). *)
let compute bars (v : View.t) (r : View.rect) ~mode ~log ~row_px ~min_px ~line o =
  o.n <- 0;
  o.active <- false;
  o.drawn <- 0;
  let n = Bars.length bars in
  let lo = if log then exp v.y0 else v.y0 and hi = if log then exp v.y1 else v.y1 in
  invalidate o bars;
  if n > 1 && r.width > 0. && r.height > 0. && v.x1 > v.x0 && hi > lo then begin
    choose_lengths bars;
    let i0 = Int.max 0 (int_of_float (Float.floor (v.x0 -. 0.5)) + 1) in
    let i1 = Int.min (n - 1) (int_of_float (Float.ceil (v.x1 +. 0.5)) - 1) in
    geo.left <- r.left;
    geo.x0 <- v.x0;
    geo.sx <- r.width /. (v.x1 -. v.x0);
    geo.top <- r.top;
    geo.y1 <- v.y1;
    geo.sy <- r.height /. (v.y1 -. v.y0);
    geo.lg <- (if log then 1. else 0.);
    (* Typical session width: bars per session at this zoom. *)
    let t = Bars.unsafe_time bars in
    let per = Float.max 1. (len.session /. ((Column.get t (n - 1) -. Column.get t 0) /. float_of_int (n - 1))) in
    let wide = Float.min per (float_of_int n) *. geo.sx in
    if i0 <= i1 && wide >= min_px then begin
      o.active <- true;
      let rows = Float.max 1. (r.height /. row_px) in
      let step = Ticks.nice_step ((hi -. lo) /. rows) in
      geo.step <- step;
      geo.line <- line;
      let times = Bars.unsafe_time bars in
      let i = ref i0 in
      while !i <= i1 do
        let id = session_id (Column.get times !i) in
        geo.target <- session_start id;
        let first = at_target bars in
        geo.target <- session_start (id +. 1.);
        let j = Int.max (!i + 1) (at_target bars) in
        let x0 = px first and x1 = px j in
        reserve o 1;
        emit o x0 r.top (x0 +. line) (r.top +. r.height) Profile.kind_separator;
        (* A session that starts off to the left keeps its profile in view,
           against the plot's edge, sized to the part that shows. *)
        let x0 = Float.max (x0 +. line +. 1.) (r.left +. line) in
        let x1 = Float.min x1 (r.left +. r.width) in
        geo.sx0 <- x0;
        geo.sx1 <- x1;
        if x1 -. x0 >= 4. then begin
        (match mode with
        | Volume ->
            (* The forming session changes every tick: build it each frame
               rather than caching it. *)
            (* Entries compare physical endpoints too, so different sessions
               mapping to the same cache slot cannot reuse one another. *)
            let id = cache_id id in
            let e = if j = n then (build o.live bars ~id ~step first j; o.live)
              else lookup o bars ~id ~step first j in
            draw_volume o e
        | Tpo -> draw_tpo o bars ~id:(Float_u.of_float id) first j);
        o.drawn <- o.drawn + 1
        end;
        i := j
      done
    end
  end

(* For tests: the volume profile of logical bars [i, j) at [step]. *)
let check_slice bars step i j =
  if not (step > 0. && Float.is_finite step) || i < 0 || j < i || j > Bars.length bars then
    invalid_arg "Sessions: invalid interval or row step"

let volume_rows bars ~step i j =
  check_slice bars step i j;
  let e = new_entry () in
  build e bars ~id:0 ~step i j;
  (e.k0, Array.init e.rows (fun k -> Float.Array.get e.up k +. Float.Array.get e.down k))

let tpo_rows bars ~step i j =
  check_slice bars step i j;
  Bars.price_range bars i j range;
  if range.lo > range.hi then (0, [||]) else begin
    choose_lengths bars;
    let id = session_id (Bars.time bars i) in
    let k0 = row_of step range.lo and k1 = row_of step range.hi in
    let counts = Array.make (row_count k0 k1) 0 in
    let start = session_start id in
    let a = ref i in
    let periods = int_of_float (Float.ceil (len.session /. len.period)) in
    for p = 0 to periods - 1 do
      let b = Int.min j (Bars.index_at_or_after bars (start +. (float_of_int (p + 1) *. len.period))) in
      if !a < b then begin
        Bars.price_range bars !a b range;
        if range.lo <= range.hi then
          for k = row_of step range.lo - k0 to row_of step range.hi - k0 do
            counts.(k) <- counts.(k) + 1
          done
      end;
      a := Int.max !a b
    done;
    (k0, counts)
  end

let session_bounds bars i =
  choose_lengths bars;
  let id = session_id (Bars.time bars i) in
  (Bars.index_at_or_after bars (session_start id), Bars.index_at_or_after bars (session_start (id +. 1.)))
