(* A page holds 32 triples of buy, sell and total lots. Page numbers are
   stable slots in [lots]. Only the small directory moves on insertion:
   [keys] holds the first [pages] page keys in ascending order, [slots]
   their offsets in [lots]. A cached miss is valid until the next insert,
   which installs the new page in the cache. *)

module Trades = Md.Trades
module Instrument = Md.Instrument

let bits = 5
let width = 1 lsl bits
let stride = 3 * width
let capacity = Sys.max_array_length / stride
let history = 64

type t = {
  mutable keys : int array;
  mutable slots : int array;
  mutable lots : int array;
  mutable pages : int;
  mutable key : int;
  mutable offset : int;
  mutable seen : int;
  mutable origin : int;
  mutable cleared : bool;  (* mid-tape: trades before [seen] aren't ours *)
  log : int array;
  mutable version : int;
  mutable logged : int;
}

let create () =
  { keys = [||]; slots = [||]; lots = [||]; pages = 0; key = 0; offset = -1; seen = 0;
    origin = 0; cleared = false;
    log = Grow.ints history; version = 0; logged = 0 }

let[@zero_alloc] position t key =
  let lo = ref 0 and hi = ref t.pages in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if t.keys.(mid) < key then lo := mid + 1 else hi := mid
  done;
  !lo

let[@zero_alloc] [@inline never] insert t key i =
  let n = t.pages in
  if n = Array.length t.keys then begin
    let cap = Int.min capacity (Grow.next ~have:n ~need:(n + 1)) in
    if cap <= n then invalid_arg "At_price: too many pages";
    let keys = Grow.ints_keep t.keys cap ~fill:0 and slots = Grow.ints_keep t.slots cap ~fill:0
    and lots = Grow.ints_keep t.lots (cap * stride) ~fill:0 in
    t.keys <- keys;
    t.slots <- slots;
    t.lots <- lots
  end;
  Grow.blit_ints t.keys i t.keys (i + 1) (n - i);
  Grow.blit_ints t.slots i t.slots (i + 1) (n - i);
  t.keys.(i) <- key;
  t.slots.(i) <- n * stride;
  t.pages <- n + 1;
  n * stride

let[@zero_alloc] [@inline never] lookup t key ~write =
  let i = position t key in
  let offset =
    if i < t.pages && t.keys.(i) = key then t.slots.(i)
    else if write then insert t key i else -1
  in
  t.key <- key;
  t.offset <- offset;
  offset

let[@inline] cell price = 3 * (price land (width - 1))

let[@zero_alloc] [@inline] read t price col =
  let key = price asr bits in
  let offset = if key = t.key then t.offset else lookup t key ~write:false in
  if offset < 0 then 0 else t.lots.(offset + cell price + col)

let[@zero_alloc] buy t price = read t price 0
let[@zero_alloc] sell t price = read t price 1
let[@zero_alloc] total t price = read t price 2

let[@inline] plus a b = if b > max_int - a then max_int else a + b

let[@zero_alloc] add t ~price ~size ~side =
  if size < 0 then invalid_arg "At_price.add: negative lots";
  if size > 0 then begin
    let key = price asr bits in
    let offset = if key = t.key && t.offset >= 0 then t.offset else lookup t key ~write:true in
    let i = offset + cell price in
    let j = match side with Trades.Buy -> i | Sell -> i + 1 | Unknown -> i + 2 in
    let a = t.lots in
    if a.(j) < max_int then begin
      if j <> i + 2 then a.(j) <- plus a.(j) size;
      a.(i + 2) <- plus a.(i + 2) size;
      t.version <- t.version + 1;
      t.logged <- Int.min history (t.logged + 1);
      t.log.(t.version land (history - 1)) <- price
    end
  end

let drop t =
  t.keys <- [||];
  t.slots <- [||];
  t.lots <- [||];
  t.pages <- 0;
  t.offset <- -1;
  t.version <- t.version + 1;
  t.logged <- 0

let clear t =
  drop t;
  t.cleared <- t.seen > 0

(* Only near the array limit can a valid batch exhaust the directory.
   Reserve its pages first. On failure, stable offsets distinguish all
   the old pages from the new (still empty) ones. *)
let[@zero_alloc] reserve t tape instrument n =
  let before = t.pages and key = t.key and offset = t.offset in
  try
    for i = t.seen to n - 1 do
      if Instrument.to_lots instrument (Trades.size tape i) > 0 then begin
        let price = Instrument.to_ticks instrument (Trades.price tape i) in
        ignore (lookup t (price asr bits) ~write:true)
      end
    done
  with Invalid_argument _ as exn ->
    let keep = ref 0 in
    for i = 0 to t.pages - 1 do
      if t.slots.(i) < before * stride then begin
        t.keys.(!keep) <- t.keys.(i);
        t.slots.(!keep) <- t.slots.(i);
        incr keep
      end
    done;
    t.pages <- before;
    t.key <- key;
    t.offset <- offset;
    raise exn

(* Validate the whole suffix before counting any of it. A bad print must
   not leave a partially applied batch that would be counted twice. *)
let[@zero_alloc] update t tape instrument =
  let n = Trades.length tape and origin = Trades.origin tape in
  if n < t.seen then invalid_arg "At_price.update: shorter tape";
  (* History in front belongs to this session unless [clear] started a
     later one, whose cursor then moves along with its trades. *)
  let moved = origin <> t.origin in
  let from = if not moved then t.seen else if t.cleared then t.seen + t.origin - origin else 0 in
  for i = from to n - 1 do
    ignore (Instrument.to_ticks instrument (Trades.price tape i));
    let size = Trades.size tape i in
    if size < 0. then invalid_arg "At_price.update: negative size";
    ignore (Instrument.to_lots instrument size)
  done;
  if moved && not t.cleared then drop t;
  t.origin <- origin;
  t.seen <- from;
  if n - from > capacity - t.pages then reserve t tape instrument n;
  for i = from to n - 1 do
    let price = Instrument.to_ticks instrument (Trades.price tape i) in
    let size = Instrument.to_lots instrument (Trades.size tape i) in
    add t ~price ~size ~side:(Trades.side tape i)
  done;
  t.seen <- n

let[@zero_alloc] version t = t.version

(* As in Depth, a reset or an overrun makes the entire range dirty. *)
let[@zero_alloc] bound t since ~lower =
  let age = t.version - since in
  if age < 0 || age > t.logged then if lower then min_int else max_int
  else begin
    let r = ref (if lower then max_int else min_int) in
    for i = 1 to age do
      let p = t.log.((since + i) land (history - 1)) in
      r := if lower then Int.min !r p else Int.max !r p
    done;
    !r
  end

let[@zero_alloc] changed_lo t ~since = bound t since ~lower:true
let[@zero_alloc] changed_hi t ~since = bound t since ~lower:false
