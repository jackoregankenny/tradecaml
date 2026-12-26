(* Volume profile: traded volume at each price over a range of bars, split
   into rising and falling bars, with the point of control (POC, the busiest
   row) and the value area (the rows around it holding 70% of the volume).

   Each bar's volume is spread evenly over its low-high range. The running
   histogram is kept on a fine base grid pinned in price space: rows at
   multiples of [base], a tenth of the power of ten at or below the display
   step, numbered by floor(price / base), so their contents don't depend on
   the view. Display rows (a nice 1-2-5 step, about [row_px] tall) are whole
   multiples of base rows and are summed per frame. Zooming out coarsens the
   base grid tenfold by summing rows, which is exact; only zooming in past
   the base grid rebuilds. As the view pans, the histogram adds and
   removes just the bars that enter or leave: a frame costs the bars
   scrolled, not the bars shown. The forming (last) bar is added just for the
   frame, so live ticks cost one bar too.

   Output is rectangles in Candles' layout (x0 y0 x1 y1 kind), growing left
   from the plot's right edge, and a POC line across the plot.

   cover restricts all bar scans to [0,length). ensure_rows reserves
   every base row before use. Coarsening maps [klo,khi) into [lo,hi)
   by floor division and sum_rows intersects each group with [klo,khi).
   Both scratch arrays cover the active prefix [0,sn). Each displayed
   row emits at most two rectangles, plus one POC for the frame. *)

let kind_va_up = 4.
let kind_va_down = 5.
let kind_up = 6.
let kind_down = 7.
let kind_poc = 8.
let kind_separator = 12.

(* Gradient kinds: family + level, 32 levels along the theme's three-stop
   ramp. Families set the opacity: strong and faint for marks drawn alone
   (TPO), soft and whisper for profiles drawn behind candles. *)
let ramp_levels = 32
let ramp_strong = 100.
let ramp_faint = 200.
let ramp_soft = 300.
let ramp_whisper = 400.

let[@inline] kind_ramp family t =
  let t = if t < 0. then 0. else if t > 1. then 1. else t in
  family +. Float.round (t *. float_of_int (ramp_levels - 1))
let value_area = 0.7

(* Float scalars in a float-only record, so they're never boxed. *)
type sc = {
  mutable step : float;  (* display row height *)
  mutable base : float;  (* histogram row height: step / ratio *)
  mutable sign : float;  (* +1 adding bars, -1 removing *)
  mutable total : float;
}

type out = {
  up : Column.t;  (* raw position k: base row k *)
  down : Column.t;
  mutable klo : int;  (* base rows [klo, khi) are allocated and zeroed *)
  mutable khi : int;
  mutable ratio : int;  (* base rows per display row *)
  mutable su : Float.Array.t;  (* display rows [s0, s0 + sn): summed for the frame *)
  mutable sd : Float.Array.t;
  mutable s0 : int;
  mutable sn : int;
  f : sc;
  mutable owner : Bars.t;
  mutable ver : int;
  mutable a : int;  (* physical bar positions [a, b) are accumulated *)
  mutable b : int;
  mutable rects : Float.Array.t;
  mutable n : int;
  mutable poc : int;  (* row index, or min_int when empty *)
  mutable va_lo : int;
  mutable va_hi : int;  (* value area rows [va_lo, va_hi] *)
}

let no_bars = Bars.create ()

let out () =
  {
    up = Column.create ~bits:8 (); down = Column.create ~bits:8 (); klo = 0; khi = 0;
    ratio = 1; su = Float.Array.create 256; sd = Float.Array.create 256; s0 = 0; sn = 0;
    f = { step = nan; base = nan; sign = 1.; total = 0. }; owner = no_bars; ver = -1; a = 0; b = 0;
    rects = Float.Array.create 1024; n = 0; poc = min_int; va_lo = 0; va_hi = -1;
  }

let rects o = o.rects
let length o = o.n
let step o = o.f.step
let poc o = o.poc
let va_lo o = o.va_lo
let va_hi o = o.va_hi
let total o = o.f.total

let[@inline] row_up o k = if k < o.s0 || k >= o.s0 + o.sn then 0. else Float.Array.unsafe_get o.su (k - o.s0)
let[@inline] row_down o k = if k < o.s0 || k >= o.s0 + o.sn then 0. else Float.Array.unsafe_get o.sd (k - o.s0)
let[@inline] row o k = row_up o k +. row_down o k

let zero o k0 k1 =
  Column.reserve_raw o.up k0 k1;
  Column.reserve_raw o.down k0 k1;
  for k = k0 to k1 - 1 do
    Column.raw_set o.up k 0.;
    Column.raw_set o.down k 0.
  done

(* Make rows [k0, k1) usable, zeroing any new ones. *)
let ensure_rows o k0 k1 =
  if o.klo >= o.khi then begin
    zero o k0 k1;
    o.klo <- k0;
    o.khi <- k1
  end
  else begin
    if k0 < o.klo then (zero o k0 o.klo; o.klo <- k0);
    if k1 > o.khi then (zero o o.khi k1; o.khi <- k1)
  end

let[@inline] base_row o p = int_of_float (Float.floor (p /. o.f.base))
let[@inline] row_of o p = int_of_float (Float.floor (p /. o.f.step))

(* Add (sign +1) or remove (-1) bars at logical indices [i, j). *)
let accumulate o bars i j =
  let h = Bars.unsafe_high bars and l = Bars.unsafe_low bars and v = Bars.unsafe_volume bars in
  let op = Bars.unsafe_open bars and cl = Bars.unsafe_close bars in
  for i = i to j - 1 do
    let lo = Column.get l i and hi = Column.get h i and vol = Column.get v i in
    if vol > 0. && lo = lo && hi = hi && hi >= lo then begin
      let col = if Column.get cl i >= Column.get op i then o.up else o.down in
      let k0 = base_row o lo and k1 = base_row o hi in
      ensure_rows o k0 (k1 + 1);
      if k0 = k1 then Column.raw_set col k0 (Column.raw col k0 +. (o.f.sign *. vol))
      else begin
        let per = o.f.sign *. vol /. (hi -. lo) in
        for k = k0 to k1 do
          let top = Float.min hi (float_of_int (k + 1) *. o.f.base)
          and bot = Float.max lo (float_of_int k *. o.f.base) in
          if top > bot then Column.raw_set col k (Column.raw col k +. (per *. (top -. bot)))
        done
      end
    end
  done

let reset o =
  o.klo <- 0;
  o.khi <- 0;
  o.a <- 0;
  o.b <- 0

(* Accumulate exactly logical bars [i, j): move the edges of the current
   range, or start over when it doesn't overlap. *)
let cover o bars i j =
  let org = Bars.origin bars in
  let a = i + org and b = j + org in
  (* Moving the edges costs the bars entering and leaving; when that's more
     than the new range, start over. *)
  let moved = Int.abs (a - o.a) + Int.abs (b - o.b) in
  if a >= o.b || b <= o.a || o.a >= o.b || moved > b - a then begin
    reset o;
    o.f.sign <- 1.;
    accumulate o bars i j
  end
  else begin
    let oi = o.a - org and oj = o.b - org in
    o.f.sign <- 1.;
    if i < oi then accumulate o bars i oi;
    if j > oj then accumulate o bars oj j;
    o.f.sign <- -1.;
    if i > oi then accumulate o bars oi i;
    if j < oj then accumulate o bars j oj
  end;
  o.a <- a;
  o.b <- b

let[@inline] div10 k = if k >= 0 then k / 10 else -((9 - k) / 10)

(* Tenfold coarser base rows, by summing: exact, and O(rows). The sums go
   through [su] and [sd], which [sum_rows] refills afterwards. *)
let[@zero_alloc] coarsen o =
  let lo = div10 o.klo and hi = div10 (o.khi - 1) + 1 in
  if Float.Array.length o.su < hi - lo then begin
    o.su <- Grow.floats (hi - lo + ((hi - lo) / 2));
    o.sd <- Grow.floats (hi - lo + ((hi - lo) / 2))
  end;
  let u = o.su and d = o.sd in
  Float.Array.fill u 0 (hi - lo) 0.;
  Float.Array.fill d 0 (hi - lo) 0.;
  for k = o.klo to o.khi - 1 do
    let j = div10 k - lo in
    Float.Array.unsafe_set u j (Float.Array.unsafe_get u j +. Column.raw o.up k);
    Float.Array.unsafe_set d j (Float.Array.unsafe_get d j +. Column.raw o.down k)
  done;
  o.klo <- 0;
  o.khi <- 0;
  ensure_rows o lo hi;
  for k = lo to hi - 1 do
    Column.raw_set o.up k (Float.Array.unsafe_get u (k - lo));
    Column.raw_set o.down k (Float.Array.unsafe_get d (k - lo))
  done;
  o.f.base <- o.f.base *. 10.

(* Display rows [k0, k1], each the sum of [ratio] base rows. *)
let sum_rows o k0 k1 =
  let n = k1 - k0 + 1 in
  if Float.Array.length o.su < n then begin
    o.su <- Grow.floats (n + (n / 2));
    o.sd <- Grow.floats (n + (n / 2))
  end;
  o.s0 <- k0;
  o.sn <- n;
  let r = o.ratio in
  for j = 0 to n - 1 do
    let a = Int.max o.klo ((k0 + j) * r) and b = Int.min o.khi ((k0 + j + 1) * r) in
    let u = ref 0. and d = ref 0. in
    for k = a to b - 1 do
      u := !u +. Column.raw o.up k;
      d := !d +. Column.raw o.down k
    done;
    Float.Array.unsafe_set o.su j !u;
    Float.Array.unsafe_set o.sd j !d
  done

(* value_area checks both input lengths. A positive total guarantees
   a POC in [0,n), and expansion must take an available neighbour even
   when a missing value would defeat a comparison with the sentinel. *)
(* POC and value area of rows [0, n) given as up and down volume (or a
   count and zeros): from the POC, take the busier of the next row above and
   below until 70% is in. Results in [va] and [va_total]. *)
type va = { mutable poc : int; mutable lo : int; mutable hi : int }
type va_total = { mutable sum : float }

let va = { poc = -1; lo = 0; hi = -1 }
let va_total = { sum = 0. }

let value_area u d n =
  if n < 0 || n > Float.Array.length u || n > Float.Array.length d then invalid_arg "Profile.value_area";
  let total = ref 0. and best = ref (-1.) in
  va.poc <- -1;
  for k = 0 to n - 1 do
    let r = Float.Array.unsafe_get u k +. Float.Array.unsafe_get d k in
    if r > 0. then total := !total +. r;
    if r > !best then (best := r; va.poc <- k)
  done;
  va_total.sum <- !total;
  if !total <= 0. then begin
    va.poc <- -1;
    va.lo <- 0;
    va.hi <- -1
  end
  else begin
    let lo = ref va.poc and hi = ref va.poc and acc = ref !best in
    let goal = value_area *. !total in
    while !acc < goal && (!lo > 0 || !hi < n - 1) do
      let above =
        if !hi < n - 1 then Float.Array.unsafe_get u (!hi + 1) +. Float.Array.unsafe_get d (!hi + 1) else -1.
      in
      let below =
        if !lo > 0 then Float.Array.unsafe_get u (!lo - 1) +. Float.Array.unsafe_get d (!lo - 1) else -1.
      in
      if !lo = 0 || (!hi < n - 1 && above >= below) then (incr hi; acc := !acc +. above) else (decr lo; acc := !acc +. below)
    done;
    va.lo <- !lo;
    va.hi <- !hi
  end

let analyse o k0 k1 =
  value_area o.su o.sd (k1 - k0 + 1);
  o.f.total <- va_total.sum;
  if va.poc < 0 then begin
    o.poc <- min_int;
    o.va_lo <- 0;
    o.va_hi <- -1
  end
  else begin
    o.poc <- k0 + va.poc;
    o.va_lo <- k0 + va.lo;
    o.va_hi <- k0 + va.hi
  end

(* Per-frame pixel mapping, float-only so it isn't boxed. *)
type geo = { mutable top : float; mutable y1 : float; mutable sy : float; mutable lg : float }

let geo = { top = 0.; y1 = 0.; sy = 0.; lg = 0. }

let[@inline] py p =
  let y = if geo.lg > 0. then View.log_y p else p in
  Float.round (geo.top +. ((geo.y1 -. y) *. geo.sy))

let[@inline] emit o x0 y0 x1 y1 kind =
  let p = o.n * Candles.stride in
  Float.Array.unsafe_set o.rects p x0;
  Float.Array.unsafe_set o.rects (p + 1) y0;
  Float.Array.unsafe_set o.rects (p + 2) x1;
  Float.Array.unsafe_set o.rects (p + 3) y1;
  Float.Array.unsafe_set o.rects (p + 4) kind;
  o.n <- o.n + 1

let range = Pyramid.range ()

(* The profile of the bars overlapping view [v], drawn into [r]: rows about
   [row_px] device px tall, the busiest [width] px wide. [log]: the view's y
   is log price. *)
let clear_frame o =
  o.n <- 0;
  o.sn <- 0;
  o.f.total <- 0.;
  o.poc <- min_int;
  o.va_lo <- 0;
  o.va_hi <- -1

let[@zero_alloc] compute bars (v : View.t) (r : View.rect) ~log ~row_px ~width ~line o =
  let n = Bars.length bars in
  let lo = if log then exp v.y0 else v.y0 and hi = if log then exp v.y1 else v.y1 in
  if n > 0 && r.width > 0. && r.height > 0. && v.x1 > v.x0 && hi > lo then begin
    let i0 = Int.max 0 (int_of_float (Float.floor (v.x0 -. 0.5)) + 1) in
    let i1 = Int.min (n - 1) (int_of_float (Float.ceil (v.x1 +. 0.5)) - 1) in
    if i0 <= i1 then begin
      (* Rows: a nice step near [row_px] at this zoom; on a log scale, at
         the middle of the view. *)
      let rows = Float.max 1. (r.height /. row_px) in
      let step = Ticks.nice_step ((hi -. lo) /. rows) in
      let step =
        if log then Ticks.nice_step ((hi -. lo) /. rows *. (sqrt (lo *. hi) /. ((lo +. hi) /. 2.)))
        else step
      in
      (* Check before converting to int. A narrow view of a very distant
         price may have representable display rows but overflow the finer
         grid. Use the display step directly in that case. *)
      Bars.price_range bars i0 (i1 + 1) range;
      let extent = if range.lo > range.hi then 0. else Float.max (Float.abs range.lo) (Float.abs range.hi) in
      let limit = float_of_int (max_int - 256) in
      if not (step > 0. && Float.is_finite step && extent /. step < limit)
         || (range.hi -. range.lo) /. step >= float_of_int (max_int / 32) then
        invalid_arg "Profile.compute: price range outside grid";
      clear_frame o;
      (* Keep the base grid while the step is a whole multiple of it,
         coarsening it past 100 base rows per display row so a bar never
         spans too many; zoomed in below it, start again at a tenth of the
         step's power of ten. Steps are 1-2-5 times a power of ten, so they
         are whole multiples of any smaller power of ten. *)
      let fits =
        let q = step /. o.f.base in
        let r = Float.round q in
        o.owner == bars && r >= 1. && Float.abs (q -. r) < 1e-6
        && extent /. o.f.base < limit
      in
      let fresh = not fits in
      if fresh then begin
        reset o;
        let base = (10. ** Float.floor (Float.log10 step)) /. 10. in
        o.f.base <- (if base > 0. && extent /. base < limit then base else step)
      end
      else
        while step /. o.f.base > 100.5 do
          coarsen o
        done;
      o.ratio <- int_of_float (Float.round (step /. o.f.base));
      let e = if fresh then 0 else Bars.min_edit_since bars o.ver in
      (* Everything before the forming bar is settled; an edit before it
         means starting over. *)
      if fresh || e < (o.b - Bars.origin bars) then reset o;
      o.f.step <- step;
      o.owner <- bars;
      o.ver <- Bars.version bars;
      cover o bars i0 (Int.min (i1 + 1) (n - 1));
      let live = i1 = n - 1 in
      if live then (o.f.sign <- 1.; accumulate o bars (n - 1) n);
      if range.lo <= range.hi then begin
        let k0 = row_of o range.lo and k1 = row_of o range.hi in
        sum_rows o k0 k1;
        analyse o k0 k1;
        let[@inline always] clipped p = int_of_float (Float.floor (Float.min limit (Float.max (-.limit) (p /. step)))) in
        let d0 = Int.max k0 (clipped lo) and d1 = Int.min k1 (clipped hi) in
        let peak = ref 0. in
        for k = d0 to d1 do
          let x = row o k in
          if x > !peak then peak := x
        done;
        let need = (d1 - d0 + 3) * 2 * Candles.stride in
        if need > Float.Array.length o.rects then o.rects <- Grow.floats (need + (need / 2));
        if !peak > 0. then begin
          geo.top <- r.top;
          geo.y1 <- v.y1;
          geo.sy <- r.height /. (v.y1 -. v.y0);
          geo.lg <- (if log then 1. else 0.);
          let right = r.left +. r.width and scale = width /. !peak in
          let noise = 1e-9 *. o.f.total in
          for k = d0 to d1 do
            let u = row_up o k and d = row_down o k in
            let u = if u > noise then u else 0. and d = if d > noise then d else 0. in
            if u +. d > 0. then begin
              let y0 = py (float_of_int (k + 1) *. step) and y1 = py (float_of_int k *. step) in
              (* A hairline between rows once they're tall enough to show it. *)
              let y1 = if y1 -. y0 >= 4. then y1 -. 1. else y1 in
              let y1 = if y1 -. y0 < 1. then y0 +. 1. else y1 in
              let inside = k >= o.va_lo && k <= o.va_hi in
              let wd = Float.round (d *. scale) and wu = Float.round (u *. scale) in
              let xd = right -. wd in
              if wd > 0. then emit o xd y0 right y1 (if inside then kind_va_down else kind_down);
              if wu > 0. then emit o (xd -. wu) y0 xd y1 (if inside then kind_va_up else kind_up)
            end
          done;
          if o.poc >= d0 && o.poc <= d1 then begin
            let y = Float.round ((py (float_of_int o.poc *. step) +. py (float_of_int (o.poc + 1) *. step)) /. 2.) in
            emit o r.left y right (y +. line) kind_poc
          end
        end
      end;
      if live then (o.f.sign <- -1.; accumulate o bars (n - 1) n)
    end else clear_frame o
  end else clear_frame o
