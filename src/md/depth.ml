(* Level-2 book: see the interface.

   A book is two halves and a change record. A half is one side's sizes,
   and the code for a half is written once for both sides. Its invariants
   are what every function below maintains:

   - Window: [sizes.(p - base)] is the size at price [p] for [p] in
     [base, base + length sizes); every price outside has size 0.
   - [count] is the number of nonzero entries.
   - [best] is the best nonzero price (highest bid, lowest ask). It is only
     meaningful while [count > 0].
   - [dir] steps from a price towards worse ones: -1 for bids, +1 for asks.
     Every nonzero price lies at or beyond [best] in direction [dir].
   - [lo, hi] contains every nonzero price, and is empty ([max_int,
     min_int]) exactly when [count = 0]. It widens on insert and is trimmed
     only by a regrow, so clearing and regrowing cost the range in use,
     not the window.

   The change record: [dirty_lo, dirty_hi] contains every price whose size
   changed since [clean], and [version] counts changes.

   The invariants make every scan bounded without bounds checks: once a
   half has [count > 0], walking from [best] in direction [dir] meets
   [count] nonzero prices before it leaves the window. *)

type side = Bid | Ask

type half = {
  mutable sizes : int array;
  mutable base : int;
  mutable count : int;
  mutable best : int;
  mutable lo : int;
  mutable hi : int;
  dir : int;
  none : int;  (* what best_bid / best_ask report when the half is empty *)
}

type t = { bids : half; asks : half; mutable dirty_lo : int; mutable dirty_hi : int; mutable version : int }

let min_window = 1024

let half ~dir ~none = { sizes = [||]; base = 0; count = 0; best = none; lo = max_int; hi = min_int; dir; none }

let create () =
  { bids = half ~dir:(-1) ~none:min_int; asks = half ~dir:1 ~none:max_int;
    dirty_lo = max_int; dirty_hi = min_int; version = 0 }

let[@inline] half_of t side = match side with Bid -> t.bids | Ask -> t.asks

(* ---- One half ---- *)

let[@inline] inside h p = p - h.base >= 0 && p - h.base < Array.length h.sizes
let[@inline] get h p = if inside h p then Array.unsafe_get h.sizes (p - h.base) else 0

(* First nonzero index at or after [i], stepping by [step]. The caller
   guarantees one exists (see the invariants), so there is no bound. Takes
   the array, not the half: [sizes] is mutable, so reading it through the
   half would reload it on every step. *)
let[@zero_alloc] [@inline] walk (a : int array) i step =
  let i = ref i in
  while Array.unsafe_get a !i = 0 do i := !i + step done;
  !i

let[@zero_alloc] [@inline] best_or_none h = if h.count = 0 then h.none else h.best

(* [dir] flips the comparison, so one test serves both sides. *)
let[@inline] better h (p : int) q = (p - q) * h.dir < 0

let[@zero_alloc] [@inline] empty_range h =
  h.lo <- max_int;
  h.hi <- min_int

(* Shrink [lo, hi] to the nonzero prices, before a regrow copies them. *)
let[@zero_alloc] trim h =
  if h.count > 0 then begin
    h.lo <- h.base + walk h.sizes (h.lo - h.base) 1;
    h.hi <- h.base + walk h.sizes (h.hi - h.base) (-1)
  end

(* A fresh window over the levels in use and [p], twice their span so a
   walking price doesn't regrow on every tick: the only allocation. *)
let[@zero_alloc assume] [@inline never] regrow h p =
  trim h;
  let lo = Int.min h.lo p and hi = Int.max h.hi p in
  let span = hi - lo + 1 in
  let sizes = Grow.ints (Int.max min_window (2 * span)) in
  let base = lo - ((Array.length sizes - span) / 2) in
  if h.count > 0 then Grow.blit_ints h.sizes (h.lo - h.base) sizes (h.lo - base) (h.hi - h.lo + 1);
  h.sizes <- sizes;
  h.base <- base

let[@zero_alloc] [@inline] added h p =
  h.count <- h.count + 1;
  if h.count = 1 || better h p h.best then h.best <- p;
  if p < h.lo then h.lo <- p;
  if p > h.hi then h.hi <- p

let[@zero_alloc] [@inline] removed h p =
  h.count <- h.count - 1;
  if h.count = 0 then empty_range h
  else if p = h.best then h.best <- h.base + walk h.sizes (p - h.base + h.dir) h.dir

(* Store a size at index [i] of [a], the half's window; true if it
   changed. *)
let[@zero_alloc] [@inline] store h a i p size =
  let old = Array.unsafe_get a i in
  if old = size then false
  else begin
    Array.unsafe_set a i size;
    if old = 0 then added h p else if size = 0 then removed h p;
    true
  end

(* The hot path: [base] and [sizes] are read once, not once for the bounds
   test and again for the store. A removal outside the window is a no-op,
   so only an insert regrows. *)
let[@zero_alloc] [@inline] put h p size =
  let a = h.sizes and i = p - h.base in
  if i >= 0 && i < Array.length a then store h a i p size
  else if size = 0 then false
  else begin
    regrow h p;
    store h h.sizes (p - h.base) p size
  end

(* Guarded on [count] because an empty range minus [base] can overflow. *)
let[@zero_alloc] [@inline never] zero h =
  if h.count > 0 then begin
    for i = h.lo - h.base to h.hi - h.base do
      Array.unsafe_set h.sizes i 0
    done;
    h.count <- 0;
    empty_range h
  end

let[@zero_alloc] level_of h k =
  if k < 0 || k >= h.count then h.none
  else begin
    let a = h.sizes and d = h.dir and i = ref (h.best - h.base) in
    for _ = 1 to k do i := walk a (!i + d) d done;
    h.base + !i
  end

(* One pass outwards from the best, counting down the levels still to sum. *)
let[@zero_alloc] cum_of h n =
  let a = h.sizes and d = h.dir in
  let s = ref 0 and left = ref (Int.min n h.count) and i = ref (h.best - h.base) in
  while !left > 0 do
    let v = Array.unsafe_get a !i in
    if v <> 0 then begin s := !s + v; decr left end;
    i := !i + d
  done;
  !s

(* ---- The book ---- *)

let[@zero_alloc] [@inline] mark t lo hi =
  if lo < t.dirty_lo then t.dirty_lo <- lo;
  if hi > t.dirty_hi then t.dirty_hi <- hi

let[@zero_alloc] set t ~side ~price ~size =
  if size < 0 then invalid_arg "Depth.set: negative size";
  if put (half_of t side) price size then begin
    mark t price price;
    t.version <- t.version + 1
  end

let[@zero_alloc] clear t =
  mark t t.bids.lo t.bids.hi;
  mark t t.asks.lo t.asks.hi;
  zero t.bids;
  zero t.asks;
  t.version <- t.version + 1

let[@zero_alloc] clean t =
  t.dirty_lo <- max_int;
  t.dirty_hi <- min_int

let[@zero_alloc] best_bid t = best_or_none t.bids
let[@zero_alloc] best_ask t = best_or_none t.asks
let[@zero_alloc] size t side price = get (half_of t side) price
let[@zero_alloc] level t side k = level_of (half_of t side) k
let[@zero_alloc] cum t side n = cum_of (half_of t side) n
let version t = t.version
let dirty_lo t = t.dirty_lo
let dirty_hi t = t.dirty_hi

let[@zero_alloc] imbalance t ~levels =
  let b = cum_of t.bids levels and a = cum_of t.asks levels in
  Float_u.of_float (if a + b = 0 then 0. else float_of_int (b - a) /. float_of_int (b + a))

let[@zero_alloc] microprice t =
  let b = t.bids and a = t.asks in
  if b.count = 0 || a.count = 0 then Float_u.of_float Float.nan
  else begin
    let bs = float_of_int (get b b.best) and as_ = float_of_int (get a a.best) in
    Float_u.of_float (((float_of_int b.best *. as_) +. (float_of_int a.best *. bs)) /. (bs +. as_))
  end

let footprint t = 8 * (Array.length t.bids.sizes + Array.length t.asks.sizes)
