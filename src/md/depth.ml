open Pure

(* Level-2 book: see the interface.

   A book is two halves and a change log. A half is one side's sizes, and
   the code for a half is written once for both sides. Its invariants are
   what every function below maintains:

   - Ring: [sizes] has a power-of-two length [mask + 1], and the size at
     price [p] in [lo, hi] is [sizes.(p land mask)].
     [hi - lo < length sizes], so no two prices in range share a slot, and
     every slot outside the range holds 0. A price moving within the ring
     therefore costs nothing: there is no base to re-centre.
   - [lo, hi] contains every nonzero price, and is empty ([max_int,
     min_int]) exactly when [count = 0]. It widens on insert and is trimmed
     only when an insert wouldn't fit.
   - [count] is the number of nonzero prices; [best] the best of them
     (highest bid, lowest ask), meaningful only while [count > 0].
   - [dir] steps from a price towards worse ones: -1 for bids, +1 for asks.
     Every nonzero price lies at or beyond [best] in direction [dir], fewer
     than [cap] ticks from it.

   So once [count > 0], walking from [best] in direction [dir] meets
   [count] nonzero prices before it leaves the range, and scans need no
   bound. Prices are within [max_price] of zero, so no difference of two
   prices overflows.

   Sparse halves (cap = 0) instead keep [0, count) of equal-length
   prices and sizes in strictly worst-to-best price order, all sizes
   positive. The best is the last entry. The mask stays -1, so a sum
   starting at count - 1 visits exactly the requested prefix by rank.
   Both representations share the change log.

   The change log: the price of change [v] is at [log.(v land log_mask)],
   and [logged] counts valid entries (at most 64) since the last clear
   or eviction. A reader must check in before a full counter cycle. *)

type side = Bid | Ask

type half = {
  mutable prices : int array;
  mutable sizes : int array;
  mutable mask : int;  (* length sizes - 1: a field, so the hot path skips the array header *)
  mutable count : int;
  mutable best : int;
  mutable lo : int;
  mutable hi : int;
  dir : int;
  cap : int;  (* the largest ring, a power of two *)
  none : int;  (* what best_bid / best_ask report when the half is empty *)
}

type t = { bids : half; asks : half; log : int array; mutable version : int; mutable logged : int; mutable dropped : int }

let min_window = 1024
let log_size = 64
let log_mask = log_size - 1
let max_price = max_int lsr 2

let pow2 n =
  let c = ref 1 in
  while !c < n do c := 2 * !c done;
  !c

let half ~dir ~none ~cap =
  { prices = [||]; sizes = [||]; mask = -1; count = 0; best = none; lo = max_int; hi = min_int; dir; cap; none }

let make cap =
  { bids = half ~dir:(-1) ~none:min_int ~cap; asks = half ~dir:1 ~none:max_int ~cap;
    log = Array.make log_size 0; version = 0; logged = 0; dropped = 0 }

let create ?(max_span = 1 lsl 16) () =
  if max_span < 1 || max_span > 1 lsl 30 then invalid_arg "Depth.create: max_span out of range";
  make (pow2 max_span)

let create_sparse () = make 0

let[@inline] half_of t side = match side with Bid -> t.bids | Ask -> t.asks

(* ---- One half ---- *)

let[@inline] in_range h p = p >= h.lo && p <= h.hi
let[@inline] get h p = if in_range h p then Array.unsafe_get h.sizes (p land h.mask) else 0

(* First nonzero price at or after [p], stepping by [step]. The caller
   guarantees one exists (see the invariants), so there is no bound. Takes
   the array, not the half: [sizes] is mutable, so reading it through the
   half would reload it on every step. *)
let[@zero_alloc] [@inline] walk (a : int array) m p step =
  let p = ref p in
  while Array.unsafe_get a (!p land m) = 0 do p := !p + step done;
  !p

let[@zero_alloc] [@inline] best_or_none h = if h.count = 0 then h.none else h.best

(* [dir] flips the comparison, so one branch-free test serves both sides. *)
let[@inline] better h (p : int) q = (p - q) * h.dir < 0

let[@zero_alloc] [@inline] empty_range h =
  h.lo <- max_int;
  h.hi <- min_int

let[@zero_alloc] [@inline] added h p =
  h.count <- h.count + 1;
  if h.count = 1 || better h p h.best then h.best <- p

let[@zero_alloc] [@inline] removed h a m p =
  h.count <- h.count - 1;
  if h.count = 0 then empty_range h else if p = h.best then h.best <- walk a m (p + h.dir) h.dir

(* Store a size at [p], in range; true if it changed. *)
let[@zero_alloc] [@inline] store h a m p size =
  let i = p land m in
  let old = Array.unsafe_get a i in
  if old = size then false
  else begin
    Array.unsafe_set a i size;
    if old = 0 then added h p else if size = 0 then removed h a m p;
    true
  end

(* ---- Making room: the slow path ---- *)

(* Shrink [lo, hi] to the nonzero prices. *)
let[@zero_alloc] trim h =
  if h.count > 0 then begin
    h.lo <- walk h.sizes (h.mask) h.lo 1;
    h.hi <- walk h.sizes (h.mask) h.hi (-1)
  end

let[@inline] span h p = Int.max h.hi p - Int.min h.lo p + 1

(* A ring twice the span, so a walking price doesn't regrow on every tick,
   copied slot by slot because the mask changes: the only allocation. *)
let[@zero_alloc] [@inline never] grow h p =
  (* Bound before doubling: the browser's largest cap is already 2^30. *)
  let width = span h p in
  let target = if width >= h.cap / 2 then h.cap else 2 * width in
  let a = Grow.ints (Int.min h.cap (pow2 (Int.max min_window target))) in
  let m = Array.length a - 1 and old = h.sizes and om = h.mask in
  if h.count > 0 then
    for q = h.lo to h.hi do
      Array.unsafe_set a (q land m) (Array.unsafe_get old (q land om))
    done;
  h.sizes <- a;
  h.mask <- m

let[@zero_alloc] fit h p =
  if span h p > h.mask + 1 then trim h;
  if span h p > h.mask + 1 then grow h p;
  h.lo <- Int.min h.lo p;
  h.hi <- Int.max h.hi p

(* Zero the levels [cap] or more ticks worse than [p], walking in from the
   worse end of the range; the number removed. *)
let[@zero_alloc] [@inline never] evict h p =
  let a = h.sizes and m = h.mask and d = h.dir and n = h.count in
  let keep = p + (d * (h.cap - 1)) and q = ref (if d < 0 then h.lo else h.hi) in
  while h.count > 0 && (!q - keep) * d > 0 do
    if Array.unsafe_get a (!q land m) <> 0 then (Array.unsafe_set a (!q land m) 0; h.count <- h.count - 1);
    q := !q - d
  done;
  if h.count = 0 then empty_range h else if d < 0 then h.lo <- Int.max h.lo keep else h.hi <- Int.min h.hi keep;
  n - h.count

let[@zero_alloc] [@inline] far h p = (p - h.best) * h.dir >= h.cap

(* ---- Sparse prices ---- *)

(* First price at least as good as p. Compare directly since a query
   (unlike a resting price) may be either int extreme. *)
let[@zero_alloc] lower h p =
  let lo = ref 0 and hi = ref h.count in
  while !lo < !hi do
    let i = !lo + ((!hi - !lo) / 2) in
    if (if h.dir < 0 then h.prices.(i) < p else h.prices.(i) > p) then lo := i + 1 else hi := i
  done;
  !lo

let[@zero_alloc] size_of h p =
  if h.cap <> 0 then get h p
  else
    let i = lower h p in
    if i < h.count && h.prices.(i) = p then h.sizes.(i) else 0

let[@zero_alloc] shift h src dst len =
  if len > 0 then begin
    Grow.blit_ints h.prices src h.prices dst len;
    Grow.blit_ints h.sizes src h.sizes dst len
  end

let[@zero_alloc] sparse_put h p size =
  let i = lower h p and n = h.count in
  let old = if i < n && h.prices.(i) = p then h.sizes.(i) else 0 in
  if old = size then false
  else begin
    if size = 0 then begin
      shift h (i + 1) i (n - i - 1);
      h.count <- n - 1
    end else begin
      if old = 0 then begin
        if n = Array.length h.sizes then begin
          if n = Sys.max_array_length then invalid_arg "Depth.set: too many levels";
          let len =
            if n > Sys.max_array_length / 2 then Sys.max_array_length
            else Grow.next ~have:n ~need:(n + 1)
          in
          let prices = Grow.ints_keep h.prices len ~fill:0 and sizes = Grow.ints_keep h.sizes len ~fill:0 in
          h.prices <- prices;
          h.sizes <- sizes
        end;
        shift h i (i + 1) (n - i);
        h.prices.(i) <- p;
        h.count <- n + 1
      end;
      h.sizes.(i) <- size
    end;
    if h.count > 0 then h.best <- h.prices.(h.count - 1);
    true
  end

(* ---- The book ---- *)

let[@zero_alloc] [@inline] reset t =
  t.version <- t.version + 1;
  t.logged <- 0

(* An insert outside the range: drop it if it is [cap] ticks or more
   worse than the best; if it is better, evict what it leaves that far behind. *)
let[@zero_alloc] [@inline never] place t h p size =
  if h.count > 0 && far h p then (t.dropped <- t.dropped + 1; false)
  else begin
    if h.count > 0 && better h p h.best then begin
      let k = evict h p in
      if k > 0 then (t.dropped <- t.dropped + k; reset t)
    end;
    fit h p;
    store h h.sizes h.mask p size
  end

(* The hot path: an update in range is one store. A removal outside the
   range is a no-op, so only an insert takes the slow path. *)
let[@zero_alloc] [@inline] put t h p size =
  if h.cap = 0 then sparse_put h p size
  else if in_range h p then store h h.sizes h.mask p size else size <> 0 && place t h p size

let[@zero_alloc] set t ~side ~price ~size =
  if size < 0 || price > max_price || price < -max_price then invalid_arg "Depth.set: negative size or price out of range";
  if put t (half_of t side) price size then begin
    let v = t.version + 1 in
    t.version <- v;
    t.logged <- Int.min log_size (t.logged + 1);
    Array.unsafe_set t.log (v land log_mask) price
  end

(* Costs the range in use, not the ring. *)
let[@zero_alloc] [@inline never] zero h =
  if h.cap = 0 then h.count <- 0
  else if h.count > 0 then begin
    let a = h.sizes and m = h.mask in
    for q = h.lo to h.hi do
      Array.unsafe_set a (q land m) 0
    done;
    h.count <- 0;
    empty_range h
  end

let[@zero_alloc] clear t =
  zero t.bids;
  zero t.asks;
  reset t

(* ---- Reading ---- *)

let[@zero_alloc] level_of h k =
  if k < 0 || k >= h.count then h.none
  else if h.cap = 0 then h.prices.(h.count - 1 - k)
  else begin
    let a = h.sizes and m = h.mask and d = h.dir and p = ref h.best in
    for _ = 1 to k do p := walk a m (!p + d) d done;
    !p
  end

(* The best level strictly worse than [p]: bounded by the range, since
   [p] may be the last. [p] is clamped so the empty values ([min_int],
   [max_int]) a ladder walks into can't overflow the comparison. *)
let[@zero_alloc] next_of h p =
  if h.cap = 0 then begin
    let i = lower h p in
    if i = 0 then h.none else h.prices.(i - 1)
  end else begin
    let a = h.sizes and m = h.mask and d = h.dir and p = Int.max (-max_price - 1) (Int.min (max_price + 1) p) in
    let q = ref (if h.count > 0 && better h p h.best then h.best else p + d) in
    while in_range h !q && Array.unsafe_get a (!q land m) = 0 do q := !q + d done;
    if in_range h !q then !q else h.none
  end

(* Sparse sums walk backwards by rank. Dense sums walk by price. *)
let[@inline] first h = if h.cap = 0 then h.count - 1 else h.best
let[@inline] step h = if h.cap = 0 then -1 else h.dir

(* The total of the [n] best levels, summed in floats so a big book can't
   wrap a 32-bit int in the browser; unboxed, so a call that isn't
   inlined boxes nothing. *)
let[@zero_alloc] [@inline] sum_of h n =
  let a = h.sizes and m = h.mask and d = step h in
  let s = ref 0. and left = ref (Int.min n h.count) and p = ref (first h) in
  while !left > 0 do
    let v = Array.unsafe_get a (!p land m) in
    if v <> 0 then (s := !s +. float_of_int v; decr left);
    p := !p + d
  done;
  Float_u.of_float !s

let[@zero_alloc] best_bid t = best_or_none t.bids
let[@zero_alloc] best_ask t = best_or_none t.asks
let[@zero_alloc] size t side price = size_of (half_of t side) price
let[@zero_alloc] count t side = (half_of t side).count
let[@zero_alloc] level t side k = level_of (half_of t side) k
let[@zero_alloc] next t side price = next_of (half_of t side) price

(* Sizes can exceed the exact integer range of a double. *)
let[@zero_alloc] cum t side n =
  let h = half_of t side in
  let a = h.sizes and m = h.mask and d = step h in
  let s = ref 0 and left = ref (Int.min n h.count) and p = ref (first h) in
  while !left > 0 do
    let v = Array.unsafe_get a (!p land m) in
    if v <> 0 then begin
      if v > max_int - !s then invalid_arg "Depth.cum: total exceeds max_int";
      s := !s + v;
      decr left
    end;
    p := !p + d
  done;
  !s

let[@zero_alloc] imbalance t ~levels =
  let b = Float_u.to_float (sum_of t.bids levels) and a = Float_u.to_float (sum_of t.asks levels) in
  Float_u.of_float (if Float.(a +. b = 0.) then 0. else (b -. a) /. (b +. a))

let[@zero_alloc] microprice t =
  let b = t.bids and a = t.asks in
  if b.count = 0 || a.count = 0 then Float_u.of_float Float.nan
  else begin
    let bs = float_of_int (size_of b b.best) and as_ = float_of_int (size_of a a.best) in
    Float_u.of_float (((float_of_int b.best *. as_) +. (float_of_int a.best *. bs)) /. (bs +. as_))
  end

(* ---- Changes ---- *)

let[@zero_alloc] version t = t.version
let[@zero_alloc] dropped t = t.dropped

(* The lowest ([lowest]) or highest price changed after [since]. *)
let[@zero_alloc] changed t since ~lowest =
  let age = t.version - since in
  if age < 0 || age > t.logged then if lowest then min_int else max_int
  else begin
    let r = ref (if lowest then max_int else min_int) in
    for i = 1 to age do
      let p = Array.unsafe_get t.log ((since + i) land log_mask) in
      if (if lowest then p < !r else p > !r) then r := p
    done;
    !r
  end

let[@zero_alloc] changed_lo t ~since = changed t since ~lowest:true
let[@zero_alloc] changed_hi t ~since = changed t since ~lowest:false
let footprint t = (if t.bids.cap = 0 then 16 else 8) * (Array.length t.bids.sizes + Array.length t.asks.sizes)
