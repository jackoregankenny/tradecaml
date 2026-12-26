(* [top] is a group number, not a tick. The middle group's low tick
   stays in the central half of the int range and the window spans at
   most a quarter of max_int. Thus even the exclusive upper edge fits.

   Rows retain their last displayed values across layout changes so that
   repaint decisions compare final cells, even after several edits between
   frames. Only [sync] writes them. The two cumulative columns are prefix
   sums in opposite directions, starting from what lies between the best
   price and the window's edge ([bid_above], [ask_below]). *)

module Depth = Md.Depth
module Volume = Micro.At_price

(* A user's few live levels stay sorted by price. A frame needs one
   binary search per side, then a walk through the visible orders. *)
type orders = { mutable prices : int array; mutable sizes : int array; mutable length : int }

let orders () = { prices = [||]; sizes = [||]; length = 0 }

let[@zero_alloc] lower_bound book p =
  let lo = ref 0 and hi = ref book.length in
  while !lo < !hi do
    let m = (!lo + !hi) lsr 1 in
    if book.prices.(m) < p then lo := m + 1 else hi := m
  done;
  !lo

let replace book price size =
  let i = lower_bound book price and n = book.length in
  let shift start dst len =
    Grow.blit_ints book.prices start book.prices dst len;
    Grow.blit_ints book.sizes start book.sizes dst len
  in
  if i < n && book.prices.(i) = price then begin
    if size > 0 then book.sizes.(i) <- size
    else (shift (i + 1) i (n - i - 1); book.length <- n - 1)
  end else if size > 0 then begin
    if n = Array.length book.prices then begin
      let cap = Grow.next ~have:n ~need:(n + 1) in
      let prices = Grow.ints_keep book.prices cap ~fill:0 and sizes = Grow.ints_keep book.sizes cap ~fill:0 in
      book.prices <- prices;
      book.sizes <- sizes
    end;
    shift i (i + 1) (n - i);
    book.prices.(i) <- price;
    book.sizes.(i) <- size;
    book.length <- n + 1
  end

type centre = Manual | Follow of { margin : int }

type row = {
  mutable price : int;
  mutable bid : int;
  mutable ask : int;
  mutable bid_cum : int;
  mutable ask_cum : int;
  mutable bought : int;
  mutable sold : int;
  mutable own_bid : int;
  mutable own_ask : int;
  mutable version : int;
}

type t = {
  depth : Depth.t;
  traded : Volume.t option;
  mutable cells : row array;
  mutable count : int;
  mutable group : int;
  mutable top : int;
  mutable centre : centre;
  mutable moved : bool;
  mutable depth_version : int;
  mutable trade_version : int;
  mutable max_size : int;
  mutable bid_above : int;
  mutable ask_below : int;
  bids : orders;
  asks : orders;
  mutable own_lo : int;
  mutable own_hi : int;
}

let empty _ =
  { price = min_int; bid = 0; ask = 0; bid_cum = 0; ask_cum = 0;
    bought = 0; sold = 0; own_bid = 0; own_ask = 0; version = 0 }

let rows t = t.count
let group t = t.group
let centre t = t.centre
let max_size t = t.max_size

let check rows group =
  if rows < 1 || rows > Sys.max_array_length || group < 1 || group > (max_int lsr 2) / rows then
    invalid_arg "Ladder: invalid rows or group"

let[@inline] bucket p g = if p >= 0 then p / g else (p + 1) / g - 1
let[@inline] tick t r = (t.top - r) * t.group
let[@inline] middle t = t.top - rows t / 2

let price t r =
  if r < 0 || r >= rows t then invalid_arg "Ladder.price: row out of bounds";
  tick t r

let row_of t p =
  if p < tick t (rows t - 1) || p >= tick t 0 + t.group then -1
  else t.top - bucket p t.group

let set_middle t mid =
  let top = mid + rows t / 2 in
  if t.top <> top then (t.top <- top; t.moved <- true)

let limit g = (max_int lsr 1) / g
let clamp g mid = let bound = limit g in Int.max (-bound) (Int.min bound mid)

let set_rows t n =
  check n t.group;
  if n <> rows t then begin
    let mid = middle t in
    let old = Array.length t.cells in
    if n > old then begin
      let cap = Int.min Sys.max_array_length (Grow.next ~have:old ~need:n) in
      t.cells <- Array.init cap (fun r -> if r < old then t.cells.(r) else empty r)
    end;
    t.count <- n;
    set_middle t mid;
    t.moved <- true
  end

let set_group t g =
  check (rows t) g;
  if g <> t.group then begin
    let mid = bucket (middle t * t.group) g in
    t.group <- g;
    set_middle t (clamp g mid);
    t.moved <- true
  end

let set_centre t mode =
  match mode with
  | Follow { margin } when margin < 0 -> invalid_arg "Ladder.set_centre: negative margin"
  | Manual | Follow _ -> t.centre <- mode

let scroll t delta =
  let mid = middle t and bound = limit t.group in
  t.centre <- Manual;
  set_middle t (mid + Int.max (-bound - mid) (Int.min (bound - mid) delta))

(* Both best prices fit Depth's price limit, so their sum fits too.
   An absent side never participates in the midpoint or margin tests. *)
let[@zero_alloc] position t ~force margin =
  let b = Depth.best_bid t.depth and a = Depth.best_ask t.depth in
  let near p =
    let r = row_of t p in
    r < margin || r >= rows t - margin
  in
  if force || (b <> min_int && near b) || (a <> max_int && near a) then
    if b <> min_int || a <> max_int then begin
      let p = if b = min_int then a else if a = max_int then b else (b + a) asr 1 in
      set_middle t (bucket p t.group)
    end

let recentre t = position t ~force:true 0

let set_own t ~side ~price ~size =
  if size < 0 then invalid_arg "Ladder.set_own: negative size";
  let book = match side with Depth.Bid -> t.bids | Ask -> t.asks in
  replace book price size;
  t.own_lo <- Int.min t.own_lo price;
  t.own_hi <- Int.max t.own_hi price

let[@inline] plus a b = if b > max_int - a then max_int else a + b
let[@inline] changed row = row.version <- row.version + 1

(* Intersect before converting to row indices. An off-screen change should
   cost nothing, and the log bounds can be min_int and max_int. *)
let[@inline] first t hi =
  if t.moved || hi >= tick t 0 then 0
  else if hi < tick t (rows t - 1) then rows t else t.top - bucket hi t.group

let[@inline] last t lo =
  if t.moved || lo < tick t (rows t - 1) then rows t - 1
  else if lo >= tick t 0 + t.group then -1 else t.top - bucket lo t.group

(* Once past the dirty range, an unchanged subtotal means the entire
   remaining suffix is unchanged, including when a sum saturates. *)
let[@zero_alloc] cumulative t ~bid start stop =
  let step = if bid then 1 else -1 in
  let i = ref start and more = ref true in
  while !more && !i >= 0 && !i < rows t do
    let row = t.cells.(!i) and prev = !i - step in
    let base =
      if prev < 0 then t.bid_above
      else if prev >= rows t then t.ask_below
      else if bid then t.cells.(prev).bid_cum else t.cells.(prev).ask_cum
    in
    let sum = plus base (if bid then row.bid else row.ask) in
    if sum <> (if bid then row.bid_cum else row.ask_cum) then begin
      if bid then row.bid_cum <- sum else row.ask_cum <- sum;
      changed row
    end else if (if bid then !i >= stop else !i <= stop) then more := false;
    i := !i + step
  done

(* Lots better than the window's edge. Usually the touch is on screen and
   this stops at once. Scrolled away, it walks from the best price. *)
let[@zero_alloc] bid_above t =
  let sum = ref 0 and p = ref (Depth.best_bid t.depth) and edge = tick t 0 + t.group in
  while !p >= edge do
    sum := plus !sum (Depth.size t.depth Bid !p);
    p := Depth.next t.depth Bid !p
  done;
  !sum

let[@zero_alloc] ask_below t =
  let sum = ref 0 and p = ref (Depth.best_ask t.depth) and edge = tick t (rows t - 1) in
  while !p < edge do
    sum := plus !sum (Depth.size t.depth Ask !p);
    p := Depth.next t.depth Ask !p
  done;
  !sum

let[@inline] largest row = Int.max row.bid row.ask

let[@zero_alloc] depth_rows t first last =
  let stale = ref false in
  for r = first to last do
    let row = t.cells.(r) and low = tick t r in
    let bid = ref 0 and ask = ref 0 in
    for p = low to low + t.group - 1 do
      bid := plus !bid (Depth.size t.depth Bid p);
      ask := plus !ask (Depth.size t.depth Ask p)
    done;
    let old = largest row in
    if row.price <> low || row.bid <> !bid || row.ask <> !ask then begin
      row.price <- low;
      row.bid <- !bid;
      row.ask <- !ask;
      changed row
    end;
    if largest row >= t.max_size then (t.max_size <- largest row; stale := false)
    else if old = t.max_size then stale := true
  done;
  if !stale then begin
    t.max_size <- 0;
    for r = 0 to rows t - 1 do t.max_size <- Int.max t.max_size (largest t.cells.(r)) done
  end;
  let above = bid_above t and below = ask_below t in
  if above <> t.bid_above then begin
    t.bid_above <- above;
    cumulative t ~bid:true 0 (Int.max 0 last)
  end else if first <= last then cumulative t ~bid:true first last;
  if below <> t.ask_below then begin
    t.ask_below <- below;
    cumulative t ~bid:false (rows t - 1) (Int.min (rows t - 1) first)
  end else if first <= last then cumulative t ~bid:false last first

let[@zero_alloc] trade_rows t v first last =
  for r = first to last do
    let row = t.cells.(r) in
    let bought = ref 0 and sold = ref 0 in
    for p = row.price to row.price + t.group - 1 do
      bought := plus !bought (Volume.buy v p);
      sold := plus !sold (Volume.sell v p)
    done;
    if row.bought <> !bought || row.sold <> !sold then begin
      row.bought <- !bought;
      row.sold <- !sold;
      changed row
    end
  done

let[@zero_alloc] own_rows t first last book ~bid =
  if first <= last then begin
    let i = ref (lower_bound book (tick t last)) in
    for r = last downto first do
      let row = t.cells.(r) and size = ref 0 in
      while !i < book.length && book.prices.(!i) < row.price + t.group do
        size := plus !size book.sizes.(!i);
        incr i
      done;
      if !size <> (if bid then row.own_bid else row.own_ask) then begin
        if bid then row.own_bid <- !size else row.own_ask <- !size;
        changed row
      end
    done
  end

let[@zero_alloc] sync t =
  (match t.centre with Manual -> () | Follow { margin } -> position t ~force:false margin);
  let d = t.depth and since = t.depth_version in
  if t.moved || since <> Depth.version d then begin
    if t.moved then t.max_size <- 0;
    depth_rows t (first t (Depth.changed_hi d ~since)) (last t (Depth.changed_lo d ~since));
    t.depth_version <- Depth.version d
  end;
  (match t.traded with
   | Some v when t.moved || t.trade_version <> Volume.version v ->
     let since = t.trade_version in
     trade_rows t v (first t (Volume.changed_hi v ~since)) (last t (Volume.changed_lo v ~since));
     t.trade_version <- Volume.version v
   | Some _ | None -> ());
  if t.moved || t.own_lo <= t.own_hi then begin
    let first = first t t.own_hi and last = last t t.own_lo in
    own_rows t first last t.bids ~bid:true;
    own_rows t first last t.asks ~bid:false;
    t.own_lo <- max_int;
    t.own_hi <- min_int
  end;
  t.moved <- false

let create ?(rows = 60) ?(group = 1) ?traded depth =
  check rows group;
  let t =
    { depth; traded; cells = Array.init rows empty; count = rows; group; top = rows / 2;
      centre = Manual; moved = true; depth_version = 0; trade_version = 0; max_size = 0;
      bid_above = 0; ask_below = 0;
      bids = orders (); asks = orders (); own_lo = max_int; own_hi = min_int }
  in
  recentre t;
  sync t;
  t

let cell t r =
  if r < 0 || r >= rows t then invalid_arg "Ladder: row out of bounds";
  t.cells.(r)

let bid t r = (cell t r).bid
let ask t r = (cell t r).ask
let bid_cum t r = (cell t r).bid_cum
let ask_cum t r = (cell t r).ask_cum
let bought t r = (cell t r).bought
let sold t r = (cell t r).sold
let own_bid t r = (cell t r).own_bid
let own_ask t r = (cell t r).own_ask
let version_of t r = (cell t r).version
