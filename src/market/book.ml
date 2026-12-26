(* Order-book depth over time: a liquidity heatmap's data.

   One column per bar holds the resting size at every price tick of a fixed
   grid, quantised to a byte on a log scale. Columns are stored in chunks
   and merged into levels of 2^k bars (the largest size at each price),
   pinned to the bars' physical positions like the candles' levels, so a
   heatmap can be drawn at any zoom from at most one column per candle.

   Real depth comes from a level-2 feed; this module also synthesises it
   from the bar path, so the heatmap has something to show without one:
   - a background book on both sides of the price, thinning with distance,
     with slowly drifting texture;
   - walls: large resting orders, more likely at round prices, that sit for
     tens to hundreds of bars, get pulled now and then, and fade fast once
     price trades through them;
   - a few large prints per bar (the trade bubbles).
   Generation is sequential (walls carry over), deterministic for a seed,
   and follows the bars incrementally: an appended bar costs one column, a
   live tick rebuilds the last one from a checkpoint, and history added in
   front costs its own columns (generated from walls of their own). Storage
   is pinned to the bars' physical positions and grows at either end. Only
   the last [cap] bars get depth. *)

let cap = 50_000
let chunk = 64  (* columns per chunk *)
let target_rows = 600

(* ---- Deterministic randomness, the same natively and in JavaScript ---- *)

let[@inline] lcg x = ((x * 1103515245) + 12345) land 0x3fffffff
let[@inline] unit x = float_of_int x /. 1073741824.

(* Value noise in [0, 1) for row [r] at time [i], smooth over [period] bars. *)
let[@inline] hash a b =
  let x = ((a * 374761393) + (b * 668265263)) land 0x3fffffff in
  let x = ((x lxor (x lsr 13)) * 1274126177) land 0x3fffffff in
  unit (x lxor (x lsr 16))

let[@inline] noise r i period =
  let q = i / period and f = float_of_int (i mod period) /. float_of_int period in
  let a = hash r q and b = hash r (q + 1) in
  let f = f *. f *. (3. -. (2. *. f)) in
  a +. ((b -. a) *. f)

(* ---- Walls ---- *)

let max_walls = 64

type walls = {
  mutable rng : int;
  mutable nw : int;
  w_row : int array;
  w_side : int array;  (* 0 bid, 1 ask *)
  w_size : Float.Array.t;  (* in units of the base size *)
  w_life : int array;
}

let new_walls seed =
  { rng = seed land 0x3fffffff; nw = 0; w_row = Array.make max_walls 0; w_side = Array.make max_walls 0;
    w_size = Float.Array.make max_walls 0.; w_life = Array.make max_walls 0 }

let copy_walls dst src =
  dst.rng <- src.rng;
  dst.nw <- src.nw;
  Array.blit src.w_row 0 dst.w_row 0 src.nw;
  Array.blit src.w_side 0 dst.w_side 0 src.nw;
  Float.Array.blit src.w_size 0 dst.w_size 0 src.nw;
  Array.blit src.w_life 0 dst.w_life 0 src.nw

let[@inline] rand w =
  w.rng <- lcg w.rng;
  unit w.rng

(* ---- Storage ---- *)

type level = {
  mutable chunks : Bytes.t array;  (* entry e is at chunk e / chunk *)
  mutable jbase : int;  (* group of entry 0 *)
  mutable va : int;  (* groups [va, vb) are up to date *)
  mutable vb : int;
}

type t = {
  seed : int;
  mutable owner : Bars.t;
  mutable ver : int;
  mutable org : int;
  mutable n : int;  (* bars with a column: [first, n) *)
  mutable first : int;
  mutable tick : float;
  mutable row0 : int;  (* price row of grid row 0: floor(price / tick) *)
  mutable rows : int;
  mutable levels : level array;  (* index 0: the columns themselves *)
  state : walls;  (* after the last column *)
  check : walls;  (* before the last column, to redo it on a tick *)
  trades : Column.t;  (* raw position 3 * (trades_per * p + m): price, size, side of bar p's mth print *)
  mutable front : int;  (* physical first bar before the last prepend, or max_int *)
  mutable epoch : int;  (* bumped when everything is rebuilt *)
  mutable changed : int;  (* first bar changed by the last sync, or max_int *)
  mutable scratch : Float.Array.t;
}

let trades_per = 2
let no_bars = Bars.create ()

let new_level () = { chunks = [||]; jbase = 0; va = 0; vb = 0 }

let create ?(seed = 7) () =
  { seed; owner = no_bars; ver = -1; org = 0; n = 0; first = 0; tick = 1.; row0 = 0; rows = 0;
    levels = [| new_level () |]; state = new_walls seed; check = new_walls seed;
    trades = Column.create (); front = max_int; epoch = 0; changed = max_int; scratch = Float.Array.make 4096 0. }

let rows t = t.rows
let tick t = t.tick
let row0 t = t.row0
let first t = t.first
let length t = t.n
let epoch t = t.epoch
let changed t = t.changed
let front t = t.front
let origin t = t.org

let level t k =
  if k >= Array.length t.levels then begin
    let a = Array.init (k + 1) (fun i -> if i < Array.length t.levels then t.levels.(i) else new_level ()) in
    t.levels <- a
  end;
  t.levels.(k)

(* reserve allocates a complete chunk of rows per entry. generate writes
   [first,n) and reserves six trade fields per physical bar. Merges clamp
   both children to the prepared level below. Public reads check both axes. *)
(* Bytes and offset of entry [j] (a group number) of level [k]. *)
let[@inline always] slot t k j =
  let lv = t.levels.(k) in
  let e = j - lv.jbase in
  (lv.chunks.(e / chunk), (e mod chunk) * t.rows)

(* Make entry [j] writable, growing the chunk list at either end. *)
let reserve t lv j =
  if Array.length lv.chunks = 0 then lv.jbase <- (if j >= 0 then j / chunk else -((chunk - 1 - j) / chunk)) * chunk;
  if j < lv.jbase then begin
    let m = (lv.jbase - j + chunk - 1) / chunk in
    let a = Array.make (m + Array.length lv.chunks) Bytes.empty in
    Array.blit lv.chunks 0 a m (Array.length lv.chunks);
    lv.chunks <- a;
    lv.jbase <- lv.jbase - (m * chunk)
  end;
  let e = j - lv.jbase in
  let c = e / chunk in
  if c >= Array.length lv.chunks then begin
    let a = Array.make (Int.max (c + 1) (2 * Array.length lv.chunks)) Bytes.empty in
    Array.blit lv.chunks 0 a 0 (Array.length lv.chunks);
    lv.chunks <- a
  end;
  if Bytes.length lv.chunks.(c) = 0 then lv.chunks.(c) <- Bytes.make (chunk * t.rows) '\000'

(* ---- One column ---- *)

(* Bound the midpoint before forming the scratch interval. All scratch
   indices are then in [0,rows), and falloff distances in [0,band].
   Missing closes use the centre, out-of-range ones the nearest edge. *)
let[@inline] row_of t p =
  let r = Float.floor (p /. t.tick) -. float_of_int t.row0 in
  if Float.is_nan r then t.rows / 2
  else if r < 0. then 0 else if r >= float_of_int t.rows then t.rows - 1 else int_of_float r

let log_top = log1p 40.
let band = 140

(* Background falloff with distance from the price, in ticks. *)
let falloff = Array.init (band + 1) (fun d -> exp (-.float_of_int d /. 45.))
let falloff = Float.Array.init (band + 1) (fun d -> falloff.(d))

(* Float fields read from the bars, unboxed. *)
type cur = { mutable hi : float; mutable lo : float; mutable cl : float; mutable op : float; mutable vol : float }

let cur = { hi = 0.; lo = 0.; cl = 0.; op = 0.; vol = 0. }

(* The column for bar [i], advancing the walls. *)
let generate t bars i =
  let w = t.state in
  let lv = t.levels.(0) in
  let j = i + t.org in
  reserve t lv j;
  let bytes, off = slot t 0 j in
  cur.hi <- Column.get (Bars.unsafe_high bars) i;
  cur.lo <- Column.get (Bars.unsafe_low bars) i;
  cur.cl <- Column.get (Bars.unsafe_close bars) i;
  cur.op <- Column.get (Bars.unsafe_open bars) i;
  cur.vol <- Column.get (Bars.unsafe_volume bars) i;
  let r_hi = row_of t cur.hi and r_lo = row_of t cur.lo and mid = row_of t cur.cl in
  (* Walls: traded through ones fade fast, some get pulled, old ones go. *)
  let k = ref 0 in
  for m = 0 to w.nw - 1 do
    let r = w.w_row.(m) and side = w.w_side.(m) in
    let crossed = (r >= r_lo && r <= r_hi) || (side = 0 && r > mid) || (side = 1 && r < mid) in
    let size = Float.Array.get w.w_size m in
    let size =
      if crossed then size *. 0.2
      else if rand w < 0.006 then 0.
      else if w.w_life.(m) <= 0 then size *. 0.75
      else size
    in
    if size >= 0.6 then begin
      w.w_row.(!k) <- r;
      w.w_side.(!k) <- side;
      Float.Array.set w.w_size !k size;
      w.w_life.(!k) <- w.w_life.(m) - 1;
      incr k
    end
  done;
  w.nw <- !k;
  (* New walls, near the price more often than far, often at round prices. *)
  if w.nw < max_walls && rand w < 0.22 then begin
    let side = if rand w < 0.5 then 0 else 1 in
    let d = 3 + int_of_float (70. *. (rand w ** 2.)) in
    let r = if side = 0 then mid - d else mid + d in
    let round = 20 in
    let r = if rand w < 0.45 then ((r + t.row0) / round * round) - t.row0 else r in
    let r = if side = 0 then Int.min r (mid - 1) else Int.max r (mid + 1) in
    w.w_row.(w.nw) <- r;
    w.w_side.(w.nw) <- side;
    Float.Array.set w.w_size w.nw (4. +. (36. *. (rand w ** 3.)));
    w.w_life.(w.nw) <- 30 + int_of_float (600. *. rand w);
    w.nw <- w.nw + 1
  end;
  (* Background on both sides of the price, then the walls; only those rows
     can hold anything. *)
  let s = t.scratch in
  let ra = Int.max 0 (mid - band) and rb = Int.min (t.rows - 1) (mid + band) in
  Bytes.fill bytes off t.rows '\000';
  for r = ra to rb do
    let d = Int.abs (r - mid) in
    if d > 0 then begin
      let tex = noise (r + t.row0) i 9 in
      Float.Array.unsafe_set s r
        ((0.08 +. (1.4 *. Float.Array.unsafe_get falloff d)) *. (0.25 +. (1.5 *. tex *. tex)))
    end
    else Float.Array.unsafe_set s r 0.
  done;
  let wa = ref ra and wb = ref rb in
  for m = 0 to w.nw - 1 do
    let r = w.w_row.(m) and size = Float.Array.get w.w_size m in
    for dr = -1 to 1 do
      let rr = r + dr in
      if rr >= 0 && rr < t.rows then begin
        (* Rows outside the band start empty. *)
        if rr < !wa then (for z = rr to !wa - 1 do Float.Array.unsafe_set s z 0. done; wa := rr);
        if rr > !wb then (for z = !wb + 1 to rr do Float.Array.unsafe_set s z 0. done; wb := rr);
        Float.Array.unsafe_set s rr (Float.Array.unsafe_get s rr +. (if dr = 0 then size else size *. 0.25))
      end
    done
  done;
  for r = !wa to !wb do
    let x = Float.Array.unsafe_get s r in
    if x > 0. then begin
      let v = log1p x /. log_top in
      let v = if v > 1. then 1. else v in
      Bytes.unsafe_set bytes (off + r) (Char.unsafe_chr (int_of_float (v *. 255.)))
    end
  done;
  (* Large prints inside the bar's range. *)
  let vol = cur.vol and up = cur.cl >= cur.op in
  let base = (i + t.org) * trades_per * 3 in
  Column.reserve_raw t.trades base (base + (trades_per * 3));
  for m = 0 to trades_per - 1 do
    let u = rand w in
    let f = rand w in
    let p = if cur.lo < 0. && cur.hi > 0. then ((1. -. f) *. cur.lo) +. (f *. cur.hi)
      else cur.lo +. ((cur.hi -. cur.lo) *. f) in
    let size = if vol = vol then vol *. (0.03 +. (0.35 *. (u ** 4.))) else 0. in
    let buy = if rand w < 0.7 then up else not up in
    Column.raw_set t.trades (base + (3 * m)) p;
    Column.raw_set t.trades (base + (3 * m) + 1) size;
    Column.raw_set t.trades (base + (3 * m) + 2) (if buy then 1. else 0.)
  done

(* ---- Following the bars ---- *)

let range = Pyramid.range ()

let rebuild t bars =
  let n = Bars.length bars in
  t.org <- Bars.origin bars;
  t.first <- Int.max 0 (n - cap);
  t.n <- t.first;
  t.epoch <- t.epoch + 1;
  t.changed <- 0;
  if n = 0 then t.rows <- 0
  else begin
    Bars.price_range bars t.first n range;
    if not (Float.is_finite range.lo && Float.is_finite range.hi) then begin
      range.lo <- 0.;
      range.hi <- 0.
    end;
    (* Scale first so opposite finite extremes cannot overflow the span. *)
    let size = float_of_int target_rows in
    let span = Float.max ((range.hi /. size) -. (range.lo /. size)) (Float.abs range.hi *. 0.01 /. size) in
    let tick = Ticks.nice_step (span *. 1.6) in
    t.tick <- (if tick > 0. && Float.is_finite tick then tick else 1.);
    (* Room either side, so history loaded later usually still fits. *)
    let margin = 0.75 *. (span /. t.tick) *. size in
    t.row0 <- int_of_float (Float.floor ((range.lo /. t.tick) -. margin));
    t.rows <- int_of_float (Float.ceil ((range.hi /. t.tick) +. margin)) - t.row0 + 1;
    if Float.Array.length t.scratch < t.rows then t.scratch <- Float.Array.make (t.rows + 64) 0.
  end;
  t.levels <- [| new_level () |];
  t.front <- max_int;
  let fresh = new_walls t.seed in
  copy_walls t.state fresh;
  copy_walls t.check fresh

(* Do the prices of bars [i, j) fit the grid? *)
let fits t bars i j =
  i >= j
  || begin
       Bars.price_range bars i j range;
       range.lo /. t.tick >= float_of_int t.row0
       && range.hi /. t.tick < float_of_int (t.row0 + t.rows)
     end

(* [k] older bars arrived in front: generate just their columns, from a
   wall state of their own, and redo the merged groups they reach. *)
let extend_front t bars k =
  let old_first = t.first + t.org in
  t.org <- Bars.origin bars;
  t.n <- t.n + k;
  let saved = new_walls 0 and front = new_walls (t.seed + old_first) in
  copy_walls saved t.state;
  copy_walls t.state front;
  for i = 0 to k - 1 do
    generate t bars i
  done;
  copy_walls t.state saved;
  t.first <- 0;
  t.front <- old_first;
  Array.iteri
    (fun lk lv ->
      if lk > 0 && lv.va < lv.vb then lv.va <- Int.max lv.va ((old_first + (1 lsl lk) - 1) asr lk))
    t.levels

(* Bring the columns up to date with [bars]. *)
let sync t bars =
  let n = Bars.length bars in
  t.changed <- max_int;
  t.front <- max_int;
  let same = t.owner == bars in
  let e = if same then Bars.min_edit_since bars t.ver else 0 in
  let k = t.org - Bars.origin bars in
  (* History in front, on the same grid and within the cap: extend. *)
  if same && k > 0 && t.rows > 0 && e >= t.n + k - 1 && t.first = 0 && t.n + k <= cap && fits t bars 0 k
  then extend_front t bars k;
  (* Rows the new bars need: rebuild if they'd leave the grid. *)
  let outside =
    same && t.rows > 0 && (t.n < n || e = t.n - 1)
    && not (fits t bars (Int.max t.first (t.n - 1)) n)
  in
  if (not same) || Bars.origin bars <> t.org || outside || t.rows = 0 || e < t.n - 1 || n - t.n >= cap
  then rebuild t bars
  else if e = t.n - 1 && t.n > t.first then begin
    (* The last bar changed: redo it from the checkpoint. *)
    t.n <- t.n - 1;
    copy_walls t.state t.check;
    t.changed <- t.n
  end;
  for i = t.n to n - 1 do
    copy_walls t.check t.state;
    generate t bars i;
    if i < t.changed then t.changed <- i
  done;
  if n - t.first > cap then begin
    (* Drop expired bars from the first partial group at every zoom.
       Its new left edge also invalidates the renderer's cached column. *)
    t.first <- n - cap;
    t.front <- t.first + t.org;
    Array.iteri
      (fun k lv ->
        if k > 0 then lv.va <- Int.max lv.va (((t.front - 1) asr k) + 1))
      t.levels
  end;
  t.n <- n;
  t.owner <- bars;
  t.ver <- Bars.version bars;
  (* Merged levels: invalidate from the first changed column. *)
  if t.changed < max_int then
    Array.iteri
      (fun k lv ->
        if k > 0 then lv.vb <- Int.min lv.vb ((t.changed + t.org) asr k))
      t.levels;
  t.levels.(0).va <- t.first + t.org;
  t.levels.(0).vb <- n + t.org

let merge t k j =
  let lv = t.levels.(k) and below = t.levels.(k - 1) in
  reserve t lv j;
  let dst, doff = slot t k j in
  let x = Int.max (2 * j) below.va and y = Int.min ((2 * j) + 1) (below.vb - 1) in
  let s1, o1 = slot t (k - 1) x and s2, o2 = slot t (k - 1) y in
  for r = 0 to t.rows - 1 do
    let p = Bytes.unsafe_get s1 (o1 + r) and q = Bytes.unsafe_get s2 (o2 + r) in
    Bytes.unsafe_set dst (doff + r) (if Char.code p >= Char.code q then p else q)
  done

(* Make level [k] valid for every bar with a column, filling in at either
   end what's missing. *)
let rec ensure t k =
  if k > 0 && t.n > t.first then begin
    let lv = level t k in
    let a = (t.first + t.org) asr k and b = ((t.n - 1 + t.org) asr k) + 1 in
    if lv.va >= lv.vb then begin
      lv.va <- a;
      lv.vb <- a
    end;
    if a < lv.va || lv.vb < b then begin
      ensure t (k - 1);
      for j = a to lv.va - 1 do merge t k j done;
      for j = lv.vb to b - 1 do merge t k j done;
      lv.va <- a;
      lv.vb <- b
    end
  end

let check_level k =
  if k < 0 || k >= Sys.int_size - 1 then invalid_arg "Book: invalid level"

let prepare t k =
  check_level k;
  if t.n = t.first then ignore (level t k : level) else ensure t k

let entries t k =
  check_level k;
  let lv = t.levels.(k) in
  (lv.va, lv.vb)

let column t ~k ~j =
  prepare t k;
  let lv = t.levels.(k) in
  if j < lv.va || j >= lv.vb then invalid_arg "Book.column";
  slot t k j

(* ---- Trades ---- *)

let[@inline] trade_at t i m =
  if i < t.first || i >= t.n || m < 0 || m >= trades_per then invalid_arg "Book: invalid print";
  ((i + t.org) * trades_per * 3) + (3 * m)
let trade_price t i m = Column.raw t.trades (trade_at t i m)
let trade_size t i m = Column.raw t.trades (trade_at t i m + 1)
let trade_buy t i m = Column.raw t.trades (trade_at t i m + 2) > 0.5

(* Resting size at bar [i], grid row [r], as stored (0..1). *)
let depth t i r =
  if i < t.first || i >= t.n || r < 0 || r >= t.rows then 0.
  else
    let b, o = slot t 0 (i + t.org) in
    float_of_int (Char.code (Bytes.get b (o + r))) /. 255.
