(* Limit order book: see the interface.

   - [orders] packs each order into 5 consecutive ints: id, qty, level_side,
     prev, next. Slot offsets are multiples of 5; nil (-1) marks an empty link.
     A slot is either on the free list through next, or in one level's doubly
     linked FIFO and the id table. [level_side] holds [level] for buys and
     [lnot level] for sells (nonnegative iff buy).
   - [slots] is a linear-probing id table of [mask + 1] buckets (a power of
     two, at most half full), each storing two ints: [id] and slot offset
     (or nil if empty). Every probe wraps by [mask].
   - Each side uses prices in priority order (bids unchanged, asks negated).
     Larger is better. Neither extreme can rest, so negation is safe and
     min_int means empty. [best] is the largest live price.
   - A page covers 16 aligned prices. Page j owns levels 16*j to 16*j+15
     in head, tail and qty. Each order stores that stable level index.
     qty is the sum of the FIFO, zero iff both ends are nil.
   - [index] is a permutation of the page slots. The first [pages] are
     nonempty, sorted by increasing base price; the rest are free, with
     base max_int (never aligned). [count] counts orders per page. Each
     cache entry is a page slot, usable only if its base still matches.
   - Trades occupy [0, nt) of four equal-length arrays. *)

type side = Buy | Sell
type tif = Day | Ioc | Fok

let nil = -1
let stride = 5
let page_bits = 4
let page_size = 1 lsl page_bits
let page_mask = page_size - 1
let cache_mask = 255

type ladder = {
  mutable head : int array;
  mutable tail : int array;
  mutable qty : int array;
  mutable base : int array;
  mutable count : int array;
  mutable index : int array;
  mutable pages : int;
  cache : int array;
  mutable best : int;
}

type t = {
  mutable orders : int array;
  mutable free : int;
  bids : ladder;
  asks : ladder;
  mutable slots : int array;
  mutable mask : int;
  mutable used : int;
  mutable t_taker : int array;
  mutable t_maker : int array;
  mutable t_price : int array;
  mutable t_qty : int array;
  mutable nt : int;
}

(* Keep every doubling representable, even with one page per order. *)
let max_trades =
  let n = ref 1 in
  while !n <= Sys.max_array_length / 2 do n := 2 * !n done;
  !n

let max_orders = max_trades / page_size

let ladder () =
  { head = Array.make page_size nil; tail = Array.make page_size nil; qty = Array.make page_size 0;
    base = [| max_int |]; count = [| 0 |]; index = [| 0 |]; pages = 0;
    cache = Array.make (cache_mask + 1) 0; best = min_int }

let create ?(orders = 4096) () =
  if orders < 0 || orders > max_orders then invalid_arg "Lob.create: orders out of range";
  let n = ref 16 in
  while !n < orders do n := 2 * !n done;
  let n = !n in
  let buf = Array.make (stride * n) 0 in
  for i = 0 to n - 1 do
    let off = stride * i in
    Array.unsafe_set buf (off + 3) nil;
    Array.unsafe_set buf (off + 4) (if i + 1 < n then off + stride else nil)
  done;
  { orders = buf; free = 0;
    bids = ladder (); asks = ladder ();
    slots = Array.make (4 * n) nil; mask = (2 * n) - 1; used = 0;
    t_taker = Array.make 256 0; t_maker = Array.make 256 0; t_price = Array.make 256 0;
    t_qty = Array.make 256 0; nt = 0 }

(* ---- Ids ---- *)

let[@inline] hash mask id =
  let x = id * 0x4f6cdd1d in
  (x lxor (x lsr 16)) land mask

(* Bucket index in [0 .. t.mask]. Present iff [slots.(2*b + 1) <> nil]. *)
let[@zero_alloc] [@inline] find_bucket t id =
  let slots = t.slots and mask = t.mask in
  let b = ref (hash mask id) in
  let s = ref (Array.unsafe_get slots ((!b lsl 1) + 1)) in
  while !s <> nil && Array.unsafe_get slots (!b lsl 1) <> id do
    b := (!b + 1) land mask;
    s := Array.unsafe_get slots ((!b lsl 1) + 1)
  done;
  !b

let[@zero_alloc] [@inline] find t id =
  Array.unsafe_get t.slots ((find_bucket t id lsl 1) + 1)

let[@zero_alloc] put t id off =
  let slots = t.slots and mask = t.mask in
  let b = ref (hash mask id) in
  while Array.unsafe_get slots ((!b lsl 1) + 1) <> nil do b := (!b + 1) land mask done;
  let k = !b lsl 1 in
  Array.unsafe_set slots k id;
  Array.unsafe_set slots (k + 1) off

(* Shift back any entry whose probe from home would stop at the hole. *)
let[@zero_alloc] remove_bucket t hole =
  let slots = t.slots and mask = t.mask in
  let hole = ref hole and j = ref ((hole + 1) land mask) in
  let s = ref (Array.unsafe_get slots ((!j lsl 1) + 1)) in
  while !s <> nil do
    let id = Array.unsafe_get slots (!j lsl 1) in
    let home = hash mask id in
    if ((!hole - home) land mask) < ((!j - home) land mask) then begin
      let hk = !hole lsl 1 in
      Array.unsafe_set slots hk id;
      Array.unsafe_set slots (hk + 1) !s;
      hole := !j
    end;
    j := (!j + 1) land mask;
    s := Array.unsafe_get slots ((!j lsl 1) + 1)
  done;
  Array.unsafe_set slots ((!hole lsl 1) + 1) nil

let[@zero_alloc] remove_slot t off =
  let id = Array.unsafe_get t.orders off in
  remove_bucket t (find_bucket t id)

(* ---- Orders ---- *)

(* Allocate everything before storing any of it: if memory runs out, the
   pool still matches its arrays. *)
let[@zero_alloc] [@inline never] grow_pool t =
  let n = Array.length t.orders / stride in
  let m = 2 * n in
  let orders = Grow.ints_keep t.orders (stride * m) ~fill:0 in
  let slots = Grow.ints_keep [||] (4 * m) ~fill:nil in
  for i = n to m - 1 do
    let off = stride * i in
    Array.unsafe_set orders (off + 3) nil;
    Array.unsafe_set orders (off + 4) (if i + 1 < m then off + stride else nil)
  done;
  t.orders <- orders;
  t.free <- stride * n;
  (* Only called when the pool is full, so every old slot is live. *)
  t.slots <- slots;
  t.mask <- (2 * m) - 1;
  for i = 0 to n - 1 do
    let off = stride * i in
    put t (Array.unsafe_get orders off) off
  done

(* [day] has made sure a slot is free. *)
let[@zero_alloc] [@inline] alloc t =
  let s = t.free in
  t.free <- Array.unsafe_get t.orders (s + 4);
  t.used <- t.used + 1;
  s

let[@zero_alloc] [@inline] release_free t s =
  Array.unsafe_set t.orders (s + 4) t.free;
  t.free <- s;
  t.used <- t.used - 1

(* ---- Pages ---- *)

let[@inline] ladder_of t buy = if buy then t.bids else t.asks
let[@inline] priority buy p = if buy then p else -p
let[@inline] page i = i lsr page_bits
let[@inline] first j = j lsl page_bits
let[@inline] price l i = Array.unsafe_get l.base (page i) + (i land page_mask)

let[@inline] page_key base =
  let x = (base asr page_bits) * 0x4f6cdd1d in
  ((x lsr 8) lxor (x lsr 16)) land cache_mask

let[@zero_alloc] [@inline never] grow_pages l =
  let n = l.pages in
  let m = 2 * n in
  l.head <- Grow.ints_keep l.head (first m) ~fill:nil;
  l.tail <- Grow.ints_keep l.tail (first m) ~fill:nil;
  l.qty <- Grow.ints_keep l.qty (first m) ~fill:0;
  l.base <- Grow.ints_keep l.base m ~fill:max_int;
  l.count <- Grow.ints_keep l.count m ~fill:0;
  l.index <- Grow.ints_keep l.index m ~fill:0;
  for j = n to m - 1 do Array.unsafe_set l.index j j done

let[@zero_alloc] position l base =
  let lo = ref 0 and hi = ref l.pages in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Array.unsafe_get l.base (Array.unsafe_get l.index mid) < base then lo := mid + 1 else hi := mid
  done;
  !lo

(* Growing is separate from inserting so that callers can do it before they
   change the book. [index] is stored last, so an interrupted growth is
   simply repeated. *)
let[@zero_alloc] [@inline] reserve_page l = if l.pages = Array.length l.index then grow_pages l

(* Shift only the index, never queues or order links. Needs a spare page. *)
let[@zero_alloc] [@inline never] insert_page l base k =
  let j = Array.unsafe_get l.index l.pages in
  if k < l.pages then Grow.blit_ints l.index k l.index (k + 1) (l.pages - k);
  Array.unsafe_set l.index k j;
  Array.unsafe_set l.base j base;
  l.pages <- l.pages + 1;
  j

let[@zero_alloc] [@inline never] free_page l j =
  let last = l.pages - 1 in
  if Array.unsafe_get l.index last <> j then begin
    let k = position l (Array.unsafe_get l.base j) in
    Grow.blit_ints l.index (k + 1) l.index k (last - k);
    Array.unsafe_set l.index last j
  end;
  Array.unsafe_set l.base j max_int;
  l.pages <- last

let[@zero_alloc] [@inline never] lookup l base key create =
  let k = position l base in
  if k < l.pages && Array.unsafe_get l.base (Array.unsafe_get l.index k) = base then begin
    let j = Array.unsafe_get l.index k in
    Array.unsafe_set l.cache key j;
    j
  end else if create then begin
    let j = insert_page l base k in
    Array.unsafe_set l.cache key j;
    j
  end
  else nil

let[@zero_alloc] [@inline] level_index l p ~create =
  let base = p land lnot page_mask in
  let key = page_key base in
  let j = Array.unsafe_get l.cache key in
  let j = if Array.unsafe_get l.base j = base then j else lookup l base key create in
  if j = nil then nil else first j + (p land page_mask)

(* Cursor for read-only walks: concatenate the indexed pages in order.
   A step across a page boundary skips the entire gap. *)
let[@inline] at l cursor = first (Array.unsafe_get l.index (page cursor)) + (cursor land page_mask)
let[@inline] start l = first (l.pages - 1) + (l.best land page_mask)

let[@zero_alloc] [@inline never] refresh_best l =
  if l.pages = 0 then l.best <- min_int
  else begin
    let i = ref (first (Array.unsafe_get l.index (l.pages - 1)) + page_mask) in
    while Array.unsafe_get l.qty !i = 0 do decr i done;
    l.best <- price l !i
  end

(* ---- Queues ---- *)

let[@zero_alloc] unlink t l i s =
  let orders = t.orders in
  let p = Array.unsafe_get orders (s + 3) and n = Array.unsafe_get orders (s + 4) in
  if p = nil then Array.unsafe_set l.head i n else Array.unsafe_set orders (p + 4) n;
  if n = nil then Array.unsafe_set l.tail i p else Array.unsafe_set orders (n + 3) p;
  Array.unsafe_set l.qty i (Array.unsafe_get l.qty i - Array.unsafe_get orders (s + 1));
  let j = page i in
  let count = Array.unsafe_get l.count j - 1 in
  Array.unsafe_set l.count j count;
  let lost_best = p = nil && n = nil && price l i = l.best in
  if count = 0 then free_page l j;
  if lost_best then refresh_best l

let[@zero_alloc] drop t l i s =
  unlink t l i s;
  remove_slot t s;
  release_free t s

let[@zero_alloc] drop_at t l i s bucket =
  unlink t l i s;
  remove_bucket t bucket;
  release_free t s

let[@zero_alloc] rest t ~id ~buy ~price ~qty ~bucket =
  let l = ladder_of t buy and p = priority buy price in
  let i = level_index l p ~create:true in
  let total = Array.unsafe_get l.qty i in
  (* An occupied same-side price cannot cross. Thus on overflow no trade
     has happened and the page already existed. Amends check before drop. *)
  if total > max_int - qty then invalid_arg "Lob.limit: depth overflow";
  let s = alloc t and orders = t.orders in
  Array.unsafe_set orders s id;
  Array.unsafe_set orders (s + 1) qty;
  Array.unsafe_set orders (s + 2) (if buy then i else lnot i);
  let tl = Array.unsafe_get l.tail i in
  Array.unsafe_set orders (s + 3) tl;
  Array.unsafe_set orders (s + 4) nil;
  if tl = nil then Array.unsafe_set l.head i s else Array.unsafe_set orders (tl + 4) s;
  Array.unsafe_set l.tail i s;
  Array.unsafe_set l.qty i (total + qty);
  let j = page i in
  Array.unsafe_set l.count j (Array.unsafe_get l.count j + 1);
  if p > l.best then l.best <- p;
  if bucket <> nil then begin
    let k = bucket lsl 1 in
    Array.unsafe_set t.slots k id;
    Array.unsafe_set t.slots (k + 1) s
  end else put t id s

(* ---- Matching ---- *)

let[@zero_alloc] [@inline never] grow_trades t =
  let n = Array.length t.t_qty in
  let g a = Grow.ints_keep a (2 * n) ~fill:0 in
  t.t_taker <- g t.t_taker;
  t.t_maker <- g t.t_maker;
  t.t_price <- g t.t_price;
  t.t_qty <- g t.t_qty

let[@zero_alloc] record t ~taker ~maker ~price ~qty =
  if t.nt = Array.length t.t_qty then grow_trades t;
  let k = t.nt in
  Array.unsafe_set t.t_taker k taker;
  Array.unsafe_set t.t_maker k maker;
  Array.unsafe_set t.t_price k price;
  Array.unsafe_set t.t_qty k qty;
  t.nt <- k + 1

let[@zero_alloc] available l limit qty =
  let need = ref qty and k = ref (start l) in
  while !need > 0 && !k >= 0 do
    let i = at l !k in
    if price l i < limit then k := -1
    else begin
      need := !need - Array.unsafe_get l.qty i;
      decr k
    end
  done;
  !need <= 0

(* One trade at most per resting order, even for a sweep. *)
let[@inline] check_trades t =
  if t.nt > max_trades - t.used then invalid_arg "Lob: clear trades before matching"

let[@zero_alloc] take t ~id ~buy ~limit ~qty =
  let rem = ref qty and l = ladder_of t (not buy) and orders = t.orders in
  while !rem > 0 && l.best <> min_int && l.best >= limit do
    let i = at l (start l) in
    let s = Array.unsafe_get l.head i in
    let mq = Array.unsafe_get orders (s + 1) in
    let f = Int.min !rem mq in
    record t ~taker:id ~maker:(Array.unsafe_get orders s) ~price:(priority (not buy) l.best) ~qty:f;
    rem := !rem - f;
    if f = mq then drop t l i s
    else begin
      Array.unsafe_set orders (s + 1) (mq - f);
      Array.unsafe_set l.qty i (Array.unsafe_get l.qty i - f)
    end
  done;
  qty - !rem

let[@inline] check_price price =
  if price = min_int || price = max_int then invalid_arg "Lob: resting price out of range"

(* Reserve before matching: running out of memory then changes nothing. *)
let[@zero_alloc] day t ~id ~buy ~price ~qty ~bucket =
  let grew = t.free = nil in
  if grew then grow_pool t;
  reserve_page (ladder_of t buy);
  let f = take t ~id ~buy ~limit:(priority (not buy) price) ~qty in
  if f < qty then rest t ~id ~buy ~price ~qty:(qty - f) ~bucket:(if grew || f > 0 then nil else bucket);
  f

let[@zero_alloc] limit t ~id ~side ~price ~qty ~tif =
  if qty <= 0 then invalid_arg "Lob.limit: quantity must be positive";
  let bucket = find_bucket t id in
  if Array.unsafe_get t.slots ((bucket lsl 1) + 1) <> nil then invalid_arg "Lob.limit: duplicate id";
  check_trades t;
  let buy = match side with Buy -> true | Sell -> false in
  match tif with
  | Day ->
      check_price price;
      if t.used = max_orders then invalid_arg "Lob.limit: order capacity exceeded";
      day t ~id ~buy ~price ~qty ~bucket
  (* No price can cross this buy. Negating min_int is impossible,
     and even max_int is a live priority for asks at min_int + 1. *)
  | Ioc | Fok when buy && price = min_int -> 0
  | Fok when not (available (ladder_of t (not buy)) (priority (not buy) price) qty) -> 0
  | Ioc | Fok -> take t ~id ~buy ~limit:(priority (not buy) price) ~qty

let[@zero_alloc] market t ~id ~side ~qty =
  if qty <= 0 then invalid_arg "Lob.market: quantity must be positive";
  if find t id <> nil then invalid_arg "Lob.market: duplicate id";
  check_trades t;
  take t ~id ~buy:(match side with Buy -> true | Sell -> false) ~limit:min_int ~qty

let[@zero_alloc] cancel t ~id =
  let bucket = find_bucket t id in
  let s = Array.unsafe_get t.slots ((bucket lsl 1) + 1) in
  if s = nil then false
  else begin
    let ls = Array.unsafe_get t.orders (s + 2) in
    let buy = ls >= 0 in
    let i = if buy then ls else lnot ls in
    drop_at t (ladder_of t buy) i s bucket;
    true
  end

let[@zero_alloc] amend t ~id ~price ~qty =
  let bucket = find_bucket t id in
  let s = Array.unsafe_get t.slots ((bucket lsl 1) + 1) in
  if s = nil then 0
  else begin
    let orders = t.orders in
    let ls = Array.unsafe_get orders (s + 2) in
    let buy = ls >= 0 in
    let i = if buy then ls else lnot ls in
    let l = ladder_of t buy in
    if qty <= 0 then (drop_at t l i s bucket; 0)
    else begin
      check_price price;
      let q = Array.unsafe_get orders (s + 1) and j = level_index l (priority buy price) ~create:false in
      if i = j && qty <= q then begin
        Array.unsafe_set l.qty i (Array.unsafe_get l.qty i - (q - qty));
        Array.unsafe_set orders (s + 1) qty;
        0
      end
      else begin
        check_trades t;
        let others = if j = nil then 0 else Array.unsafe_get l.qty j - (if i = j then q else 0) in
        if others > max_int - qty then invalid_arg "Lob.amend: depth overflow";
        reserve_page l;
        drop_at t l i s bucket;
        day t ~id ~buy ~price ~qty ~bucket:nil
      end
    end
  end

(* ---- Queries ---- *)

let[@zero_alloc] best_bid t = t.bids.best
let[@zero_alloc] best_ask t = if t.asks.best = min_int then max_int else -t.asks.best

let[@zero_alloc] depth t side price =
  if price = min_int || price = max_int then 0
  else begin
    let buy = match side with Buy -> true | Sell -> false in
    let l = ladder_of t buy in
    let i = level_index l (priority buy price) ~create:false in
    if i = nil then 0 else Array.unsafe_get l.qty i
  end

let[@zero_alloc] level t side k =
  let buy = match side with Buy -> true | Sell -> false in
  let l = ladder_of t buy in
  let cursor = ref (start l) and left = ref k in
  while !cursor >= 0 && !left > 0 do
    decr cursor;
    if !cursor >= 0 && Array.unsafe_get l.qty (at l !cursor) > 0 then decr left
  done;
  if !cursor < 0 || k < 0 then (if buy then min_int else max_int)
  else priority buy (price l (at l !cursor))

let[@zero_alloc] resting t id =
  let s = find t id in
  if s = nil then 0 else Array.unsafe_get t.orders (s + 1)

let[@zero_alloc] orders t = t.used
let[@zero_alloc] trades t = t.nt

let[@zero_alloc] [@inline] trade t (a : int array) k =
  if k < 0 || k >= t.nt then invalid_arg "Lob: trade index out of range";
  Array.unsafe_get a k

let[@zero_alloc] trade_taker t k = trade t t.t_taker k
let[@zero_alloc] trade_maker t k = trade t t.t_maker k
let[@zero_alloc] trade_price t k = trade t t.t_price k
let[@zero_alloc] trade_qty t k = trade t t.t_qty k
let[@zero_alloc] clear_trades t = t.nt <- 0
