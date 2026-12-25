(* Limit order book: see the interface.

   Layout, all flat int arrays:
   - the order pool, by slot: id, remaining qty, price, side, and next/prev
     links. Free slots are chained through [o_next].
   - a ladder per side: price p is level p - lo, holding the head and tail
     slots of its FIFO and its total quantity. The ladder grows to take
     new prices at either end.
   - an open-addressing table (linear probing) from id to slot. Removal
     shifts later entries back instead of leaving tombstones, so a
     steady stream of adds and cancels never needs a rehash.
   - the trade buffer: taker, maker, price, qty.
   Only growth allocates, through Grow's assumed slow paths. *)

type side = Buy | Sell
type tif = Day | Ioc | Fok

let nil = -1
let free_key = min_int

type ladder = { mutable head : int array; mutable tail : int array; mutable qty : int array; mutable count : int }

type t = {
  (* order pool *)
  mutable o_id : int array;
  mutable o_qty : int array;
  mutable o_price : int array;
  mutable o_buy : int array;  (* 1 buy, 0 sell *)
  mutable o_next : int array;
  mutable o_prev : int array;
  mutable free : int;
  (* price levels [lo, lo + width) *)
  mutable lo : int;
  mutable width : int;
  bids : ladder;
  asks : ladder;
  mutable best_bid : int;
  mutable best_ask : int;
  (* id -> slot *)
  mutable keys : int array;
  mutable vals : int array;
  mutable used : int;  (* keys in the table *)
  (* trades *)
  mutable t_taker : int array;
  mutable t_maker : int array;
  mutable t_price : int array;
  mutable t_qty : int array;
  mutable nt : int;
}

let[@zero_alloc] [@inline never] fill (a : int array) i n v =
  for k = i to i + n - 1 do
    Array.unsafe_set a k v
  done

(* [n] ints with [a]'s [len] first ones at [off], the rest [v]. *)
let[@zero_alloc] [@inline never] regrow (a : int array) ~len ~off n v =
  let b = Grow.ints n in
  fill b 0 n v;
  Grow.blit_ints a 0 b off len;
  b

let ladder () = { head = [||]; tail = [||]; qty = [||]; count = 0 }

let create ?(orders = 4096) () =
  (* A power of two, so the id table's size is one too. *)
  let n = ref 16 in
  while !n < orders do n := 2 * !n done;
  let n = !n in
  let t =
    { o_id = Array.make n 0; o_qty = Array.make n 0; o_price = Array.make n 0; o_buy = Array.make n 0;
      o_next = Array.init n (fun i -> if i + 1 < n then i + 1 else nil); o_prev = Array.make n nil; free = 0;
      lo = 0; width = 0; bids = ladder (); asks = ladder (); best_bid = min_int; best_ask = max_int;
      keys = Array.make (4 * n) free_key; vals = Array.make (4 * n) nil; used = 0;
      t_taker = Array.make 256 0; t_maker = Array.make 256 0; t_price = Array.make 256 0;
      t_qty = Array.make 256 0; nt = 0 }
  in
  t

(* ---- Ids ---- *)

let[@inline] hash t id = ((id * 0x2545F4914F6CDD1D) lsr 11) land (Array.length t.keys - 1)

let[@zero_alloc] find t id =
  let mask = Array.length t.keys - 1 in
  let i = ref (hash t id) and r = ref nil and go = ref true in
  while !go do
    let k = Array.unsafe_get t.keys !i in
    if k = id then begin
      r := Array.unsafe_get t.vals !i;
      go := false
    end
    else if k = free_key then go := false
    else i := (!i + 1) land mask
  done;
  !r

let[@zero_alloc] put t id slot =
  let mask = Array.length t.keys - 1 in
  let i = ref (hash t id) in
  while Array.unsafe_get t.keys !i <> free_key do
    i := (!i + 1) land mask
  done;
  t.used <- t.used + 1;
  Array.unsafe_set t.keys !i id;
  Array.unsafe_set t.vals !i slot

(* Delete by backward shift: walk the run after the hole and move back
   each entry whose home isn't cyclically in (hole, here]; it would be
   unreachable past the hole otherwise. *)
let[@zero_alloc] remove t id =
  let mask = Array.length t.keys - 1 in
  let i = ref (hash t id) and go = ref true in
  while !go do
    let k = Array.unsafe_get t.keys !i in
    if k = id || k = free_key then go := false else i := (!i + 1) land mask
  done;
  if Array.unsafe_get t.keys !i = id then begin
    t.used <- t.used - 1;
    let j = ref !i and go = ref true in
    while !go do
      j := (!j + 1) land mask;
      let k = Array.unsafe_get t.keys !j in
      if k = free_key then go := false
      else begin
        let h = hash t k in
        let stays = if !i <= !j then h > !i && h <= !j else h > !i || h <= !j in
        if not stays then begin
          Array.unsafe_set t.keys !i k;
          Array.unsafe_set t.vals !i (Array.unsafe_get t.vals !j);
          i := !j
        end
      end
    done;
    Array.unsafe_set t.keys !i free_key
  end

(* Keep the table at most half full: double it. Growth, so an assumed slow
   path like the others. *)
let[@zero_alloc assume] [@inline never] rehash t =
  let n = Array.length t.keys in
  let keys = t.keys and vals = t.vals in
  t.keys <- Grow.ints (2 * n);
  t.vals <- Grow.ints (2 * n);
  fill t.keys 0 (2 * n) free_key;
  t.used <- 0;
  for i = 0 to n - 1 do
    let k = Array.unsafe_get keys i in
    if k <> free_key then put t k (Array.unsafe_get vals i)
  done

(* ---- The pool ---- *)

let[@zero_alloc assume] [@inline never] grow_pool t =
  let n = Array.length t.o_id in
  let m = 2 * n in
  let g a v = regrow a ~len:n ~off:0 m v in
  t.o_id <- g t.o_id 0;
  t.o_qty <- g t.o_qty 0;
  t.o_price <- g t.o_price 0;
  t.o_buy <- g t.o_buy 0;
  t.o_prev <- g t.o_prev nil;
  t.o_next <- g t.o_next nil;
  for i = n to m - 1 do
    Array.unsafe_set t.o_next i (if i + 1 < m then i + 1 else t.free)
  done;
  t.free <- n

let[@zero_alloc] alloc t =
  if t.free = nil then grow_pool t;
  let s = t.free in
  t.free <- Array.unsafe_get t.o_next s;
  s

let[@zero_alloc] release t s =
  Array.unsafe_set t.o_next s t.free;
  t.free <- s

(* ---- Levels ---- *)

(* Widen the ladder to hold price [p], with room to spare. *)
let[@zero_alloc assume] [@inline never] widen t p =
  let lo = if t.width = 0 then p - 512 else Int.min t.lo (p - (t.width / 2)) in
  let hi = if t.width = 0 then p + 512 else Int.max (t.lo + t.width) (p + 1 + (t.width / 2)) in
  let w = hi - lo and off = if t.width = 0 then 0 else t.lo - lo and len = t.width in
  let g (l : ladder) =
    l.head <- regrow l.head ~len ~off w nil;
    l.tail <- regrow l.tail ~len ~off w nil;
    l.qty <- regrow l.qty ~len ~off w 0
  in
  g t.bids;
  g t.asks;
  t.lo <- lo;
  t.width <- w

let[@inline] ladder_of t buy = if buy then t.bids else t.asks

let[@zero_alloc] push t (l : ladder) i s q =
  let tl = Array.unsafe_get l.tail i in
  Array.unsafe_set t.o_prev s tl;
  Array.unsafe_set t.o_next s nil;
  if tl = nil then Array.unsafe_set l.head i s else Array.unsafe_set t.o_next tl s;
  Array.unsafe_set l.tail i s;
  Array.unsafe_set l.qty i (Array.unsafe_get l.qty i + q);
  l.count <- l.count + 1

let[@zero_alloc] unlink t (l : ladder) i s =
  let p = Array.unsafe_get t.o_prev s and n = Array.unsafe_get t.o_next s in
  if p = nil then Array.unsafe_set l.head i n else Array.unsafe_set t.o_next p n;
  if n = nil then Array.unsafe_set l.tail i p else Array.unsafe_set t.o_prev n p;
  Array.unsafe_set l.qty i (Array.unsafe_get l.qty i - Array.unsafe_get t.o_qty s);
  l.count <- l.count - 1

(* The best bid at or below level [i], the best ask at or above it. *)
let[@zero_alloc] next_bid t i =
  if t.bids.count = 0 then min_int
  else begin
    let i = ref i in
    while !i >= 0 && Array.unsafe_get t.bids.head !i = nil do decr i done;
    if !i < 0 then min_int else t.lo + !i
  end

let[@zero_alloc] next_ask t i =
  if t.asks.count = 0 then max_int
  else begin
    let i = ref i in
    while !i < t.width && Array.unsafe_get t.asks.head !i = nil do incr i done;
    if !i >= t.width then max_int else t.lo + !i
  end

(* After level [i] of a side lost orders: move the best price off it if it
   emptied. *)
let[@zero_alloc] settle t buy i =
  if buy then begin
    if t.lo + i = t.best_bid && Array.unsafe_get t.bids.head i = nil then t.best_bid <- next_bid t (i - 1)
  end
  else if t.lo + i = t.best_ask && Array.unsafe_get t.asks.head i = nil then t.best_ask <- next_ask t (i + 1)

(* Take resting order [s] out of the book. *)
let[@zero_alloc] drop t s =
  let buy = Array.unsafe_get t.o_buy s = 1 and i = Array.unsafe_get t.o_price s - t.lo in
  unlink t (ladder_of t buy) i s;
  remove t (Array.unsafe_get t.o_id s);
  release t s;
  settle t buy i

let[@zero_alloc] rest t ~id ~buy ~price ~qty =
  if price < t.lo || price >= t.lo + t.width then widen t price;
  if 2 * (t.used + 1) > Array.length t.keys then rehash t;
  let s = alloc t in
  Array.unsafe_set t.o_id s id;
  Array.unsafe_set t.o_qty s qty;
  Array.unsafe_set t.o_price s price;
  Array.unsafe_set t.o_buy s (if buy then 1 else 0);
  push t (ladder_of t buy) (price - t.lo) s qty;
  put t id s;
  if buy then (if price > t.best_bid then t.best_bid <- price)
  else if price < t.best_ask then t.best_ask <- price

(* ---- Matching ---- *)

let[@zero_alloc assume] [@inline never] grow_trades t =
  let n = Array.length t.t_qty in
  let g a = regrow a ~len:n ~off:0 (2 * n) 0 in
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

(* Whether [qty] is available on the side a [buy] order takes from, at
   prices no worse than [limit]. *)
let[@zero_alloc] available t ~buy ~limit ~qty =
  let need = ref qty and i = ref (if buy then t.best_ask - t.lo else t.best_bid - t.lo) in
  let l = ladder_of t (not buy) in
  if (buy && t.best_ask = max_int) || ((not buy) && t.best_bid = min_int) then false
  else begin
    (* Clamp to the ladder before subtracting: [limit - t.lo] overflows for
       limits near [max_int] or [min_int]. *)
    let last =
      if buy then Int.max (t.lo - 1) (Int.min limit (t.lo + t.width - 1)) - t.lo
      else Int.min (t.lo + t.width) (Int.max limit t.lo) - t.lo
    in
    while !need > 0 && (if buy then !i <= last else !i >= last) do
      need := !need - Array.unsafe_get l.qty !i;
      if buy then incr i else decr i
    done;
    !need <= 0
  end

(* Trade a [buy] (or sell) order of [qty] down to [limit]; the quantity
   traded. *)
let[@zero_alloc] take t ~id ~buy ~limit ~qty =
  let rem = ref qty in
  let l = ladder_of t (not buy) in
  (* The empty sides' sentinels (max_int, min_int) would pass a market
     order's limit, so check emptiness first. *)
  while
    !rem > 0
    && if buy then t.best_ask <> max_int && t.best_ask <= limit else t.best_bid <> min_int && t.best_bid >= limit
  do
    let px = if buy then t.best_ask else t.best_bid in
    let i = px - t.lo in
    let s = ref (Array.unsafe_get l.head i) in
    while !rem > 0 && !s <> nil do
      let m = !s in
      let mq = Array.unsafe_get t.o_qty m in
      let f = Int.min !rem mq in
      record t ~taker:id ~maker:(Array.unsafe_get t.o_id m) ~price:px ~qty:f;
      rem := !rem - f;
      if f = mq then begin
        s := Array.unsafe_get t.o_next m;
        unlink t l i m;
        remove t (Array.unsafe_get t.o_id m);
        release t m
      end
      else begin
        Array.unsafe_set t.o_qty m (mq - f);
        Array.unsafe_set l.qty i (Array.unsafe_get l.qty i - f)
      end
    done;
    settle t (not buy) i
  done;
  qty - !rem

let[@zero_alloc] limit t ~id ~side ~price ~qty ~tif =
  if qty <= 0 then invalid_arg "Lob.limit: quantity must be positive";
  if find t id <> nil then invalid_arg "Lob.limit: duplicate id";
  let buy = match side with Buy -> true | Sell -> false in
  match tif with
  | Fok when not (available t ~buy ~limit:price ~qty) -> 0
  | Day ->
      let f = take t ~id ~buy ~limit:price ~qty in
      if f < qty then rest t ~id ~buy ~price ~qty:(qty - f);
      f
  | Ioc | Fok -> take t ~id ~buy ~limit:price ~qty

let[@zero_alloc] market t ~id ~side ~qty =
  if qty <= 0 then invalid_arg "Lob.market: quantity must be positive";
  match side with
  | Buy -> take t ~id ~buy:true ~limit:max_int ~qty
  | Sell -> take t ~id ~buy:false ~limit:min_int ~qty

let[@zero_alloc] cancel t ~id =
  let s = find t id in
  if s = nil then false
  else begin
    drop t s;
    true
  end

let[@zero_alloc] amend t ~id ~price ~qty =
  let s = find t id in
  if s = nil then 0
  else if qty <= 0 then begin
    drop t s;
    0
  end
  else begin
    let q = Array.unsafe_get t.o_qty s and buy = Array.unsafe_get t.o_buy s = 1 in
    if price = Array.unsafe_get t.o_price s && qty <= q then begin
      (* Smaller at the same price: keep the place in the queue. *)
      let l = ladder_of t buy and i = price - t.lo in
      Array.unsafe_set l.qty i (Array.unsafe_get l.qty i - (q - qty));
      Array.unsafe_set t.o_qty s qty;
      0
    end
    else begin
      drop t s;
      limit t ~id ~side:(if buy then Buy else Sell) ~price ~qty ~tif:Day
    end
  end

(* ---- Queries ---- *)

let best_bid t = t.best_bid
let best_ask t = t.best_ask

let[@zero_alloc] depth t side price =
  if price < t.lo || price >= t.lo + t.width then 0
  else Array.unsafe_get (match side with Buy -> t.bids | Sell -> t.asks).qty (price - t.lo)

let[@zero_alloc] level t side k =
  match side with
  | Buy ->
      let p = ref t.best_bid in
      for _ = 1 to k do
        if !p <> min_int then p := next_bid t (!p - t.lo - 1)
      done;
      !p
  | Sell ->
      let p = ref t.best_ask in
      for _ = 1 to k do
        if !p <> max_int then p := next_ask t (!p - t.lo + 1)
      done;
      !p

let[@zero_alloc] resting t id =
  let s = find t id in
  if s = nil then 0 else Array.unsafe_get t.o_qty s

let orders t = t.bids.count + t.asks.count
let trades t = t.nt
let trade_taker t k = t.t_taker.(k)
let trade_maker t k = t.t_maker.(k)
let trade_price t k = t.t_price.(k)
let trade_qty t k = t.t_qty.(k)
let clear_trades t = t.nt <- 0
