(* Level-2 book: see the interface.

   Both sides share one window [base, base + width): size at price p on a
   side is that side's array at p - base. [lo_used, hi_used] bounds the
   prices that may hold a size (it only widens until a clear or a regrow),
   so clear zeroes that range rather than the window, and a regrow copies
   it. Best prices, the used range and the dirty range are absolute
   prices, so they survive a regrow unchanged. *)

type side = Bid | Ask

type t = {
  window : int;
  mutable base : int;
  mutable width : int;
  mutable bids : int array;
  mutable asks : int array;
  mutable nbid : int;  (* levels on each side *)
  mutable nask : int;
  mutable best_bid : int;
  mutable best_ask : int;
  mutable lo_used : int;
  mutable hi_used : int;
  mutable dirty_lo : int;
  mutable dirty_hi : int;
  mutable version : int;
}

let create ?(window = 1024) () =
  { window = Int.max 16 window; base = 0; width = 0; bids = [||]; asks = [||]; nbid = 0; nask = 0;
    best_bid = min_int; best_ask = max_int; lo_used = max_int; hi_used = min_int;
    dirty_lo = max_int; dirty_hi = min_int; version = 0 }

let[@zero_alloc] [@inline never] zero (a : int array) i j =
  for k = i to j do
    Array.unsafe_set a k 0
  done

(* Re-centre the window on the levels still present and price [p], with
   room to spare on both sides: the only allocation. The levels in use are
   found by a scan of the used range, so levels the feed removed behind a
   walking price stop counting. *)
let[@zero_alloc assume] [@inline never] regrow t p =
  let lo = ref max_int and hi = ref min_int in
  if t.lo_used <= t.hi_used then
    for q = t.lo_used to t.hi_used do
      let i = q - t.base in
      if Array.unsafe_get t.bids i <> 0 || Array.unsafe_get t.asks i <> 0 then begin
        if q < !lo then lo := q;
        hi := q
      end
    done;
  let olo = !lo and ohi = !hi in
  let lo = Int.min olo p and hi = Int.max ohi p in
  let span = hi - lo + 1 in
  let w = Int.max t.window (2 * span) in
  let base = lo - ((w - span) / 2) in
  let bids = Grow.ints w and asks = Grow.ints w in
  if olo <= ohi then begin
    Grow.blit_ints t.bids (olo - t.base) bids (olo - base) (ohi - olo + 1);
    Grow.blit_ints t.asks (olo - t.base) asks (olo - base) (ohi - olo + 1)
  end;
  t.bids <- bids;
  t.asks <- asks;
  t.base <- base;
  t.width <- w;
  t.lo_used <- olo;
  t.hi_used <- ohi

(* The best bid at or below index [i], the best ask at or above it. *)
let[@zero_alloc] next_bid t i =
  if t.nbid = 0 then min_int
  else begin
    let i = ref i in
    while !i >= 0 && Array.unsafe_get t.bids !i = 0 do decr i done;
    if !i < 0 then min_int else t.base + !i
  end

let[@zero_alloc] next_ask t i =
  if t.nask = 0 then max_int
  else begin
    let i = ref i in
    while !i < t.width && Array.unsafe_get t.asks !i = 0 do incr i done;
    if !i >= t.width then max_int else t.base + !i
  end

let[@zero_alloc] [@inline] changed t p =
  if p < t.dirty_lo then t.dirty_lo <- p;
  if p > t.dirty_hi then t.dirty_hi <- p;
  if p < t.lo_used then t.lo_used <- p;
  if p > t.hi_used then t.hi_used <- p;
  t.version <- t.version + 1

let[@zero_alloc] set t ~side ~price ~size =
  if size < 0 then invalid_arg "Depth.set: negative size";
  let i = price - t.base in
  let inside = i >= 0 && i < t.width in
  if inside || size <> 0 then begin
    if not inside then regrow t price;
    let i = price - t.base in
    match side with
    | Bid ->
        let old = Array.unsafe_get t.bids i in
        if old <> size then begin
          Array.unsafe_set t.bids i size;
          if old = 0 then begin
            t.nbid <- t.nbid + 1;
            if price > t.best_bid then t.best_bid <- price
          end
          else if size = 0 then begin
            t.nbid <- t.nbid - 1;
            if price = t.best_bid then t.best_bid <- next_bid t (i - 1)
          end;
          changed t price
        end
    | Ask ->
        let old = Array.unsafe_get t.asks i in
        if old <> size then begin
          Array.unsafe_set t.asks i size;
          if old = 0 then begin
            t.nask <- t.nask + 1;
            if price < t.best_ask then t.best_ask <- price
          end
          else if size = 0 then begin
            t.nask <- t.nask - 1;
            if price = t.best_ask then t.best_ask <- next_ask t (i + 1)
          end;
          changed t price
        end
  end

let[@zero_alloc] clear t =
  if t.nbid + t.nask > 0 then begin
    let a = t.lo_used - t.base and b = t.hi_used - t.base in
    zero t.bids a b;
    zero t.asks a b;
    if t.lo_used < t.dirty_lo then t.dirty_lo <- t.lo_used;
    if t.hi_used > t.dirty_hi then t.dirty_hi <- t.hi_used
  end;
  t.nbid <- 0;
  t.nask <- 0;
  t.best_bid <- min_int;
  t.best_ask <- max_int;
  t.lo_used <- max_int;
  t.hi_used <- min_int;
  t.version <- t.version + 1

let best_bid t = t.best_bid
let best_ask t = t.best_ask
let version t = t.version
let dirty_lo t = t.dirty_lo
let dirty_hi t = t.dirty_hi

let[@zero_alloc] clean t =
  t.dirty_lo <- max_int;
  t.dirty_hi <- min_int

let[@zero_alloc] levels t side = match side with Bid -> t.nbid | Ask -> t.nask

let[@zero_alloc] size t side price =
  let i = price - t.base in
  if i < 0 || i >= t.width then 0
  else Array.unsafe_get (match side with Bid -> t.bids | Ask -> t.asks) i

let[@zero_alloc] level t side k =
  match side with
  | Bid ->
      let p = ref t.best_bid in
      for _ = 1 to k do
        if !p <> min_int then p := next_bid t (!p - t.base - 1)
      done;
      !p
  | Ask ->
      let p = ref t.best_ask in
      for _ = 1 to k do
        if !p <> max_int then p := next_ask t (!p - t.base + 1)
      done;
      !p

(* Walk out from the best price until [n] levels are summed; bounded by
   the level count, so it never scans past the last level. *)
let[@zero_alloc] cum t side n =
  match side with
  | Bid ->
      let n = Int.min n t.nbid and i = ref (t.best_bid - t.base) and k = ref 0 and s = ref 0 in
      while !k < n do
        let v = Array.unsafe_get t.bids !i in
        if v <> 0 then begin s := !s + v; incr k end;
        decr i
      done;
      !s
  | Ask ->
      let n = Int.min n t.nask and i = ref (t.best_ask - t.base) and k = ref 0 and s = ref 0 in
      while !k < n do
        let v = Array.unsafe_get t.asks !i in
        if v <> 0 then begin s := !s + v; incr k end;
        incr i
      done;
      !s

let[@zero_alloc] imbalance t ~levels =
  let b = cum t Bid levels and a = cum t Ask levels in
  if a + b = 0 then Float_u.of_float 0.
  else Float_u.of_float (float_of_int (b - a) /. float_of_int (b + a))

let[@zero_alloc] microprice t =
  if t.nbid = 0 || t.nask = 0 then Float_u.of_float Float.nan
  else begin
    let bs = float_of_int (Array.unsafe_get t.bids (t.best_bid - t.base))
    and as_ = float_of_int (Array.unsafe_get t.asks (t.best_ask - t.base)) in
    Float_u.of_float
      (((float_of_int t.best_bid *. as_) +. (float_of_int t.best_ask *. bs)) /. (bs +. as_))
  end

let footprint t = 8 * (t.width * 2 + 16)
