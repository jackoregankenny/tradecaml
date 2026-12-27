open Pure

let no_bid = min_int
let no_ask = max_int

(* Money overflows [int] after 2^31 ticks in JavaScript. A wrong sign there
   would look like a profit. *)
let too_much () = invalid_arg "Blind: amount exceeds int range"

let[@inline] add a b =
  let sum = a + b in
  if (a lxor sum) land (b lxor sum) < 0 then too_much () else sum

let[@inline] multiply price lots =
  let product = price * lots in
  if lots > 1 && product / lots <> price then too_much () else product

(* What each of a Hindsight record's events looked like when it happened, in
   the first [n] entries. *)
module Recorder = struct
  type ('e : immutable_data) t = {
    hindsight : Hindsight.t;
    mutable times : int array;
    mutable seen : 'e array;
    mutable n : int;
    mutable finished : bool;
  }

  let create hindsight =
    if Hindsight.length hindsight > 0 then invalid_arg "Blind.Recorder.create: record has events";
    { hindsight; times = [||]; seen = [||]; n = 0; finished = false }

  let see t ~time e =
    if t.finished then invalid_arg "Blind.Recorder.see: finished";
    if Hindsight.length t.hindsight <> t.n + 1 then invalid_arg "Blind.Recorder.see: not one event since the last";
    if t.n > 0 && time < t.times.(t.n - 1) then invalid_arg "Blind.Recorder.see: time ran backwards";
    if not (Hindsight.sized t.hindsight) then invalid_arg "Blind.Recorder.see: no size at best price";
    if t.n = Array.length t.times then begin
      let size = Int.max 16 (2 * t.n) in
      let seen = Array.make size e in
      Stdlib.Array.blit t.seen 0 seen 0 t.n;
      t.times <- Colstore.Grow.ints_keep t.times size ~fill:0;
      t.seen <- seen
    end;
    t.times.(t.n) <- time;
    t.seen.(t.n) <- e;
    t.n <- t.n + 1
end

(* Events [first] to [stop - 1] of a finished recorder, whose earlier ones are
   still the past.

   Only Recorder.see writes these private arrays, and it checks [finished].
   Events have kind immutable_data. Hindsight.freeze closes the other
   write path, even through the caller's original handle. The arrays and
   the record stay aliased: the two halves of a split share them. *)
module Day = struct
  type ('e : immutable_data) t : immutable_data = {
    hindsight : Hindsight.t @@ aliased;
    times : int array @@ aliased;
    seen : 'e array @@ aliased;
    first : int;
    stop : int;
  }
  [@@unsafe_allow_any_mode_crossing]

  let length t = t.stop - t.first
end

module Sealed = struct
  type ('e : immutable_data) t = Sealed of 'e Day.t @@ aliased
end

(* The number of times at or before [time], or before it, among the first [n]. *)
let[@inline] search (times : int array) n time ~ties =
  let lo = ref 0 and hi = ref n in
  while !lo < !hi do
    let mid = !lo + ((!hi - !lo) lsr 1) in
    if times.(mid) < time || (ties && times.(mid) = time) then lo := mid + 1 else hi := mid
  done;
  !lo

let finish (r : _ Recorder.t) =
  if r.finished then invalid_arg "Blind: recorder already finished";
  if Hindsight.length r.hindsight <> r.n then invalid_arg "Blind: last event not seen";
  Hindsight.freeze r.hindsight;
  r.finished <- true;
  { Day.hindsight = r.hindsight; times = r.times; seen = r.seen; first = 0; stop = r.n }

(* [unique] rules out aliases. [once] also rules out reusing the day
   as the default of an optional argument. *)
let split r ~from : #(_ * _) @ unique once =
  let day = finish r in
  let cut = search day.times day.stop from ~ties:false in
  #({ day with stop = cut }, Sealed.Sealed { day with first = cut })

type quote = #{ bid : int; bid_size : int; ask : int; ask_size : int }

module Grow = Colstore.Grow

(* One table per opposing side. The triple at each occupied slot is
   (price, last event checked, lots already had). No deletions: even a
   price that empties has at most one slot for the whole run. *)
module Had = struct
  type t = { mutable data : int array; mutable used : int }

  let create () = { data = Array.make 12 min_int; used = 0 }

  let[@zero_alloc] slot (a : int array) price =
    let mask = Array.length a / 3 - 1 and x = price * 0x4f6cdd1d in
    let i = ref ((x lxor (x lsr 16)) land mask) in
    while a.(3 * !i) <> min_int && a.(3 * !i) <> price do i := (!i + 1) land mask done;
    3 * !i

  let[@zero_alloc] grow t =
    let a = t.data in
    let b = Grow.ints_keep [||] (2 * Array.length a) ~fill:min_int in
    for i = 0 to Array.length a / 3 - 1 do
      let p = a.(3 * i) in
      if p <> min_int then Grow.blit_ints a (3 * i) b (slot b p) 3
    done;
    t.data <- b

  (* Each change to a level is passed at most once by fewest. *)
  let[@zero_alloc] get t h side price at =
    if 6 * t.used = Array.length t.data then grow t;
    let a = t.data in
    let i = slot a price in
    if a.(i) = min_int then begin
      a.(i) <- price;
      a.(i + 2) <- 0;
      t.used <- t.used + 1
    end else if a.(i + 1) < at && a.(i + 2) > 0 then
      a.(i + 2) <- Int.min a.(i + 2) (Hindsight.fewest h ~side ~price ~from:a.(i + 1) ~until:at);
    a.(i + 1) <- at;
    i + 2
end

(* Each side has two queues in the same pool. Slot zero links the ends.
   [next/prev] are all orders that could trade, new ones still in flight
   last. [younger/older] are just those still wanted: a pending cancel
   can leave a hole anywhere. Either queue can lose an order in O(1).
   Totals include fills. Only a new order can increase exposure. *)
type order = {
  mutable next : int;
  mutable prev : int;
  mutable younger : int;
  mutable older : int;
  mutable issued : int;
  mutable total : int;
  mutable filled : int;
  mutable left : int;
  mutable born : int;
  mutable price : int;
}

let empty next =
  { next; prev = 0; younger = 0; older = 0; issued = max_int; total = 0;
    filled = 0; left = 0; born = -1; price = 0 }

type working = {
  side : Hindsight.side;
  opposite : Hindsight.side;
  none : int;
  had : Had.t;
  mutable orders : order array;
  mutable free : int;
  mutable fills : int;
  mutable wanted : int;
  mutable size : int;
  mutable exposure : int;  (* resting plus incoming new lots *)
}

let working side opposite none =
  { side; opposite; none; had = Had.create (); orders = [|empty 0; empty 0|]; free = 1;
    fills = Hindsight.never; wanted = none; size = 0; exposure = 0 }

module Past = struct
  type ('e : immutable_data) t = {
    day : 'e Day.t;
    mutable at : int;
    mutable position : int;
    mutable cash : int;
    buy : working;
    sell : working;
  }

  let[@zero_alloc] event (p @ local) = p.at
  let[@zero_alloc] time (p @ local) = p.day.times.(p.at)
  let[@zero_alloc] seen (p @ local) = p.day.seen.(p.at)

  let[@zero_alloc] ago (p @ local) n =
    if n < 0 || n > p.at then invalid_arg "Blind.Past.ago";
    p.day.seen.(p.at - n)

  let[@zero_alloc] as_of (p @ local) ~time =
    if time > p.day.times.(p.at) then invalid_arg "Blind.Past.as_of: later than now";
    p.day.seen.(Int.max 0 (search p.day.times (p.at + 1) time ~ties:true - 1))

  let[@zero_alloc] position (p @ local) = p.position
  let[@zero_alloc] cash (p @ local) = p.cash
  let[@zero_alloc] bid (p @ local) = p.buy.wanted
  let[@zero_alloc] ask (p @ local) = p.sell.wanted
  let[@zero_alloc] bid_size (p @ local) = p.buy.size
  let[@zero_alloc] ask_size (p @ local) = p.sell.size

  (* A limit near [max_int] means no limit, so stop there. *)
  let[@inline] clamped a b =
    let sum = a + b in
    if (a lxor sum) land (b lxor sum) >= 0 then sum else if a < 0 then min_int else max_int

  let[@inline] room held w limit =
    let spare = clamped limit (-add held w.exposure) in
    if spare < 0 then spare else clamped spare w.size

  let[@zero_alloc] [@inline always] can_buy (p @ local) ~limit = room p.position p.buy limit
  let[@zero_alloc] [@inline always] can_sell (p @ local) ~limit = room (-p.position) p.sell limit
end

type ('e : immutable_data) strategy =
  | Strategy : ('e : immutable_data) 's.
      { start : (unit -> 's) @@ stateless portable;
        step : ('s -> 'e Past.t @ local -> quote) @@ stateless portable }
      -> 'e strategy

let strategy ~start step = Strategy { start; step }

module Fee = struct
  type t = Per_lot of float | Of_value of float
  let per_lot x = Per_lot x
  let of_value x = Of_value x
  let charge fee lots value = match fee with Per_lot rate -> rate *. lots | Of_value rate -> rate *. value
end

module Result = struct
  type t = {
    trades : int; bought : int; sold : int; taken : int; refused : int; sent : int;
    value : float; taken_value : float; cash : int; closing : int;
  }

  let position r = r.bought - r.sold
  let worth r = add r.cash r.closing

  let profit r ~make ~take =
    let taken = float_of_int r.taken in
    let made = float_of_int r.bought +. float_of_int r.sold -. taken in
    float_of_int (worth r)
    -. Fee.charge make made (r.value -. r.taken_value)
    -. Fee.charge take (taken +. float_of_int (abs (position r))) (r.taken_value +. abs_float (float_of_int r.closing))
end

module Log = struct
  type t = { mutable data : int array; mutable n : int }
  let create () = { data = [||]; n = 0 }
  let[@zero_alloc] length t = t.n

  let[@zero_alloc] record t event flags price lots merge =
    if merge then t.data.(4 * t.n - 1) <- add t.data.(4 * t.n - 1) lots
    else begin
      let i = 4 * t.n in
      if i = Array.length t.data then t.data <- Grow.ints_keep t.data (Int.max 64 (2 * i)) ~fill:0;
      t.data.(i) <- event;
      t.data.(i + 1) <- flags;
      t.data.(i + 2) <- price;
      t.data.(i + 3) <- lots;
      t.n <- t.n + 1
    end

  let[@inline] get t i field =
    if i < 0 || i >= t.n then invalid_arg "Blind.Log";
    t.data.(4 * i + field)

  let[@zero_alloc] event t i = get t i 0
  let[@zero_alloc] side t i : Hindsight.side = if get t i 1 land 1 = 0 then Buy else Sell
  let[@zero_alloc] taken t i = get t i 1 >= 2
  let[@zero_alloc] price t i = get t i 2
  let[@zero_alloc] lots t i = get t i 3
end

(* A single message ring preserves send order even when times repeat.
   An order slot may be reused: only one new order per side per event,
   so any message older than [issued] belongs to a previous occupant. *)
type message = {
  mutable event : int;
  mutable side : Hindsight.side;
  mutable slot : int;
  mutable price : int;
  mutable total : int;
}

let message () = { event = 0; side = Buy; slot = 0; price = 0; total = 0 }

type tally = {
  log : Log.t option;
  mutable messages : message array;
  mutable head : int;
  mutable sent : int;
  mutable trades : int;
  mutable bought : int;
  mutable sold : int;
  mutable taken : int;
  mutable refused : int;
  mutable last : int;
  mutable flags : int;
  mutable event : int;
  mutable value : float#;
  mutable taken_value : float#;
}

(* Only the two pool expansions allocate records, in geometric batches. *)
let[@zero_alloc assume] [@inline never] grow_messages t =
  let a = t.messages in
  let n = Array.length a in
  t.messages <- Stdlib.Array.init (2 * n) (fun i ->
      if (i - t.head) land (2 * n - 1) < n then a.(i land (n - 1)) else message ())

let[@zero_alloc assume] [@inline never] grow_orders w =
  let a = w.orders in
  let n = Array.length a in
  w.orders <- Stdlib.Array.init (2 * n) (fun i ->
      if i < n then a.(i) else empty ((i + 1) land (2 * n - 1)));
  w.free <- n

let[@inline] message_at t i = t.messages.(i land (Array.length t.messages - 1))

let[@zero_alloc] send t (w : working) event slot price total =
  if t.sent - t.head = Array.length t.messages then grow_messages t;
  let m = message_at t t.sent in
  m.event <- event;
  m.side <- w.side;
  m.slot <- slot;
  m.price <- price;
  m.total <- total;
  t.sent <- add t.sent 1

let[@zero_alloc] top_up t w event price lots =
  if w.free = 0 then grow_orders w;
  let a = w.orders and i = w.free in
  let o = a.(i) in
  w.free <- o.next;
  o.prev <- a.(0).prev;
  o.next <- 0;
  a.(o.prev).next <- i;
  a.(0).prev <- i;
  o.older <- a.(0).older;
  o.younger <- 0;
  a.(o.older).younger <- i;
  a.(0).older <- i;
  o.issued <- event;
  o.total <- lots;
  o.filled <- 0;
  o.left <- 0;
  o.born <- -1;
  w.exposure <- add w.exposure lots;
  send t w event i price lots

let[@inline] unlink w (o : order) =
  w.orders.(o.older).younger <- o.younger;
  w.orders.(o.younger).older <- o.older

let[@zero_alloc] change t w event price size =
  let extra = size - w.size in
  if price <> w.wanted then begin
    let left = ref size and i = ref w.orders.(0).younger in
    while !i <> 0 do
      let o = w.orders.(!i) in
      let keep = Int.min !left (o.total - o.filled) in
      if keep = 0 then unlink w o;
      o.total <- o.filled + keep;
      send t w event !i price o.total;
      left := !left - keep;
      i := o.younger
    done
  end else if extra < 0 then begin
    let cut = ref (-extra) in
    while !cut > 0 do
      let i = w.orders.(0).older in
      let o = w.orders.(i) in
      let n = Int.min !cut (o.total - o.filled) in
      o.total <- o.total - n;
      if o.total = o.filled then unlink w o;
      send t w event i price o.total;
      cut := !cut - n
    done
  end;
  if extra > 0 then top_up t w event price extra;
  w.size <- size;
  w.wanted <- price

let[@inline] first w = w.orders.(w.orders.(0).next)

let[@zero_alloc] schedule h w after =
  let o = first w in
  w.fills <- if o.born < 0 then Hindsight.never
    else Hindsight.fill_after h ~side:w.side ~price:o.price ~at:o.born ~after

(* Only the part still wanted changes the strategy's quote. The exchange
   can fill more while a reduction is on its way. *)
let[@inline] forget w (o : order) lots =
  let wanted = o.total - o.filled in
  if wanted > 0 then begin
    w.size <- w.size - Int.min lots wanted;
    if w.size = 0 then w.wanted <- w.none;
    if lots >= wanted then unlink w o
  end

let[@zero_alloc] retire w i (o : order) =
  w.orders.(o.prev).next <- o.next;
  w.orders.(o.next).prev <- o.prev;
  o.issued <- max_int;
  o.next <- w.free;
  w.free <- i

let[@zero_alloc] trade t (p : _ Past.t) (w : working) (o : order) price lots ~taken =
  let buy = w.side = Buy in
  let amount = multiply (if buy then -price else price) lots in
  p.cash <- add p.cash amount;
  if buy then t.bought <- add t.bought lots else t.sold <- add t.sold lots;
  p.position <- t.bought - t.sold;
  let value = abs_float (float_of_int amount) in
  t.value <- Float_u.of_float (Float_u.to_float t.value +. value);
  if taken then begin
    t.taken <- add t.taken lots;
    t.taken_value <- Float_u.of_float (Float_u.to_float t.taken_value +. value)
  end;
  let flags = (if buy then 0 else 1) lor (if taken then 2 else 0) in
  let merge = t.event = p.at && t.flags = flags && t.last = price in
  if not merge then t.trades <- add t.trades 1;
  t.event <- p.at;
  t.flags <- flags;
  t.last <- price;
  (match t.log with None -> () | Some log -> Log.record log p.at flags price lots merge);
  forget w o lots;
  o.filled <- o.filled + lots;
  o.left <- o.left - lots;
  w.exposure <- w.exposure - lots

let[@inline] crosses (w : working) limit price = match w.side with Buy -> price <= limit | Sell -> price >= limit

(* An execution behind a younger order also reached every older one.
   Deduct all our earlier fills at this event from each order's reach. *)
let passive t (p : _ Past.t) w =
  let h = p.day.hindsight and event = p.at and price = (first w).price in
  let rec local_ fill used =
    let i = w.orders.(0).next in
    let o = w.orders.(i) in
    if o.born < 0 then used
    else
      let reach = Hindsight.fill_lots h ~at:o.born ~event ~side:w.side ~price in
      let lots = Int.min o.left (reach - used) in
      if lots <= 0 then used
      else begin
        trade t p w o price lots ~taken:false;
        if o.left = 0 then (retire w i o; fill (used + lots)) else used + lots
      end
  in
  let filled = fill 0 in
  let local_ remaining = ref filled in
  Hindsight.iter_rests h ~event ~side:w.opposite ~f:(fun ~price:tick ~lots ->
      if !remaining > 0 && crosses w price tick then begin
        let n = Int.min !remaining lots in
        let i = Had.get w.had h w.opposite tick event in
        let shown = Hindsight.size h ~at:event ~price:tick ~side:w.opposite in
        let a = w.had.data in
        a.(i) <- a.(i) + Int.min n (shown - a.(i));
        remaining := !remaining - n
      end);
  schedule h w event

let[@zero_alloc] available h w at price =
  let i = Had.get w.had h w.opposite price at in
  #(i, Hindsight.size h ~at ~side:w.opposite ~price - w.had.data.(i))

let[@zero_alloc] rec take t (p : _ Past.t) w (o : order) price post_only =
  if crosses w o.price price then begin
    let h = p.day.hindsight in
    let #(i, lots) = available h w p.at price in
    if lots > 0 then begin
      if post_only then begin
        t.refused <- add t.refused 1;
        forget w o o.left;
        w.exposure <- w.exposure - o.left;
        o.left <- 0
      end else begin
        let n = Int.min o.left lots in
        trade t p w o price n ~taken:true;
        w.had.data.(i) <- w.had.data.(i) + n
      end
    end;
    if o.left > 0 && price <> o.price then
      take t p w o (Hindsight.next h ~at:p.at ~side:w.opposite ~price) post_only
  end

let[@zero_alloc] deliver t (p : _ Past.t) (m : message) post_only =
  let w = match m.side with Buy -> p.buy | Sell -> p.sell in
  let o = w.orders.(m.slot) in
  if m.event >= o.issued then begin
    let left = Int.max 0 (m.total - o.filled) in
    if o.born >= 0 then w.exposure <- w.exposure - (o.left - left);
    o.left <- left;
    let h = p.day.hindsight and head = o.prev = 0 in
    if left > 0 && (o.born < 0 || o.price <> m.price) then begin
      o.born <- p.at;
      o.price <- m.price;
      (* For the head, fill combines the touch check with the first
         queue lookup. A top-up behind it only needs the touch. *)
      let hit = if head then Hindsight.fill h ~at:p.at ~side:w.side ~price:m.price else Hindsight.marketable in
      if hit = Hindsight.marketable then begin
        take t p w o (Hindsight.best h ~side:w.opposite ~at:p.at) post_only;
        if head && o.left > 0 then schedule h w p.at
      end else w.fills <- hit
    end;
    if o.left = 0 then begin
      retire w m.slot o;
      if head then schedule h w p.at
    end
  end

let[@zero_alloc] closing (p : _ Past.t) last =
  if p.position = 0 then 0
  else
    let w = if p.position > 0 then p.sell else p.buy in
    let side = w.opposite and h = p.day.hindsight and at = p.at in
    let local_ amount price lots = multiply (if p.position > 0 then price else -price) lots in
    let rec local_ walk left cash last price =
      if price = min_int || price = max_int then add cash (amount last left)
      else
        let #(_, lots) = available h w at price in
        let n = Int.min left lots in
        let cash = add cash (amount price n) in
        if n = left then cash
        else walk (left - n) cash (if n > 0 then price else last) (Hindsight.next h ~at ~side ~price)
    in
    walk (abs p.position) 0 last (Hindsight.best h ~at ~side) [@nontail]

let run ?log (day : _ Day.t) ~delay ~post_only (Strategy s) =
  if delay < 0 then invalid_arg "Blind.run: negative delay";
  (match log with None -> () | Some (log : Log.t) -> log.n <- 0);
  let { Day.first; stop; times; _ } = day in
  let buy = working Buy Sell no_bid and sell = working Sell Buy no_ask in
  let p = { Past.day; at = first; position = 0; cash = 0; buy; sell } in
  let t = { log; messages = [|message (); message ()|]; head = 0; sent = 0; trades = 0;
            bought = 0; sold = 0; taken = 0; refused = 0; last = 0; flags = 0; event = -1;
            value = #0.; taken_value = #0. } in
  let state = s.start () in
  let rec arrive i =
    let m = message_at t t.head in
    let sent = times.(m.event) in
    if sent <= max_int - delay &&
       (if i + 1 = stop then sent + delay <= times.(i) else sent + delay < times.(i + 1)) then begin
      deliver t p m post_only;
      t.head <- t.head + 1;
      if t.head < t.sent then arrive i
    end
  in
  for i = first to stop - 1 do
    p.at <- i;
    if buy.fills = i then passive t p buy;
    if sell.fills = i then passive t p sell;
    let #{ bid; bid_size; ask; ask_size } = s.step state p in
    let[@inline always] active price size = size > 0 && price <> no_bid && price <> no_ask in
    let bid = if active bid bid_size then bid else no_bid in
    let ask = if active ask ask_size then ask else no_ask in
    if bid >= ask then invalid_arg "Blind.run: bid at or above ask";
    let bid_size = if bid = no_bid then 0 else bid_size in
    let ask_size = if ask = no_ask then 0 else ask_size in
    if bid <> buy.wanted || bid_size <> buy.size then change t buy i bid bid_size;
    if ask <> sell.wanted || ask_size <> sell.size then change t sell i ask ask_size;
    if t.head < t.sent then arrive i
  done;
  { Result.trades = t.trades; bought = t.bought; sold = t.sold; taken = t.taken; refused = t.refused;
    sent = t.sent; cash = p.cash; closing = closing p t.last;
    value = Float_u.to_float t.value; taken_value = Float_u.to_float t.taken_value }

let test ?log (Sealed.Sealed day @ once) ~delay ~post_only strategy = run ?log day ~delay ~post_only strategy
