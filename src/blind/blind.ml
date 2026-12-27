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

(* Lots gone at each price of one side. [data] is a hash table of triples: the
   price, the last event looked at and the count. No price is ever removed. *)
module Gone = struct
  type t = { side : Hindsight.side; mutable data : int array; mutable used : int }

  let create side = { side; data = Array.make 12 min_int; used = 0 }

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

  (* No more can be gone than has shown throughout. *)
  let[@zero_alloc] get t h ~at price =
    if 6 * t.used = Array.length t.data then grow t;
    let a = t.data in
    let i = slot a price in
    if a.(i) = min_int then begin
      a.(i) <- price;
      a.(i + 2) <- 0;
      t.used <- t.used + 1
    end else if a.(i + 2) > 0 then begin
      let least = Hindsight.fewest h ~side:t.side ~price ~from:a.(i + 1) ~until:at in
      a.(i + 2) <- Int.min a.(i + 2) least
    end;
    a.(i + 1) <- at;
    a.(i + 2)

  let[@zero_alloc] add t h ~at price lots =
    let n = get t h ~at price in
    t.data.(slot t.data price + 2) <- n + lots
end

let[@inline] better side a b = match side with Hindsight.Buy -> a > b | Sell -> a < b

(* How many a new order would wait behind, at the prices where we know. They
   are triples, best price first: the price, the last event checked, and the
   number less [extra], so that everyone's can rise at once. Look for a price
   that has shown nothing, and drop it, only on the way to a worse one. *)
module Waiting = struct
  type t = { side : Hindsight.side; mutable data : int array; mutable stop : int; mutable extra : int }

  let create side = { side; data = [||]; stop = 0; extra = 0 }

  let[@zero_alloc] shift t i by =
    if t.stop + by > Array.length t.data then t.data <- Grow.ints_keep t.data (Int.max 6 (2 * t.stop)) ~fill:0;
    let from = Int.max i (i - by) in
    Grow.blit_ints t.data from t.data (from + by) (t.stop - from);
    t.stop <- t.stop + by

  (* The most at this price or a better one, and the first entry past it. *)
  let[@zero_alloc] ahead t h ~at price =
    let most = ref 0 and i = ref 0 in
    while !i < t.stop && not (better t.side price t.data.(!i)) do
      let a = t.data in
      if Hindsight.fewest h ~side:t.side ~price:a.(!i) ~from:a.(!i + 1) ~until:at = 0 then shift t !i (-3)
      else begin
        a.(!i + 1) <- at;
        most := Int.max !most (a.(!i + 2) + t.extra);
        i := !i + 3
      end
    done;
    #(!most, !i)

  (* At least [least] wait at [price], and [more] have joined them. Those are
     ahead of anyone new at a worse price too. *)
  let[@zero_alloc] remember t h ~at price ~least more =
    let #(most, stop) = ahead t h ~at price in
    let known = stop > 0 && t.data.(stop - 3) = price in
    let i = if known then stop - 3 else stop in
    t.extra <- add t.extra more;
    for j = 0 to i / 3 - 1 do t.data.(3 * j + 2) <- t.data.(3 * j + 2) - more done;
    let n = add (Int.max least most) more in
    if n > 0 then begin
      if not known then shift t i 3;
      t.data.(i) <- price;
      t.data.(i + 1) <- at;
      t.data.(i + 2) <- n - t.extra
    end
end

(* Slot 0 links the ends of the exchange queue, best price first, then
   oldest. Orders still on their way have no place in it yet. Independently,
   [older] and [younger] link orders still wanted at each price. An order
   can be wanted at one price while trading at another. *)
type order = {
  mutable next : int;
  mutable prev : int;
  mutable younger : int;
  mutable older : int;
  mutable issued : int;  (* the event it was sent at *)
  mutable want : int;
  mutable total : int;  (* lots wanted of it, with those [filled] *)
  mutable filled : int;
  mutable left : int;  (* lots at the exchange *)
  mutable born : int;  (* its place in the queue, or -1 before it arrives *)
  mutable behind : int;  (* lots that must reach it first *)
  mutable price : int;
  mutable fresh : int;  (* lots that came to rest in the current event *)
  mutable spare : int;  (* lots that reached it less those we already traded *)
}

let empty next =
  { next; prev = 0; younger = 0; older = 0; issued = max_int; want = 0; total = 0;
    filled = 0; left = 0; born = -1; behind = 0; price = 0; fresh = 0; spare = 0 }

(* The first [count] levels are wanted, best first. During a change they
   include both old and new prices. [target] is zero between changes. *)
type level = {
  mutable tick : int;
  mutable lots : int;
  mutable oldest : int;
  mutable youngest : int;
  mutable target : int;
}

let level () = { tick = 0; lots = 0; oldest = 0; youngest = 0; target = 0 }

type working = {
  side : Hindsight.side;
  opposite : Hindsight.side;
  none : int;
  gone : Gone.t;
  waiting : Waiting.t;
  mutable orders : order array;
  mutable free : int;
  mutable fills : int;  (* the next event that reaches one of [orders] *)
  mutable stale : bool;  (* [fills] needs working out again *)
  mutable levels : level array;
  mutable count : int;
  mutable wanted : int;
  mutable size : int;
  mutable exposure : int;  (* resting plus incoming new lots *)
  mutable changed : bool;
}

let working side opposite none =
  { side; opposite; none; gone = Gone.create opposite; waiting = Waiting.create side;
    orders = [|empty 0; empty 0|]; free = 1; fills = Hindsight.never; stale = false; levels = [|level ()|];
    count = 0; wanted = none; size = 0; exposure = 0; changed = false }

let[@zero_alloc] rec locate w price i =
  if i = w.count || not (better w.side w.levels.(i).tick price) then i else locate w price (i + 1)

let[@zero_alloc] at_price w price =
  let i = locate w price 0 in
  if i < w.count && w.levels.(i).tick = price then w.levels.(i).lots else 0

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

  let[@zero_alloc] bid_at (p @ local) ~price = at_price p.buy price
  let[@zero_alloc] ask_at (p @ local) ~price = at_price p.sell price

  (* A limit near [max_int] means no limit, so stop there. *)
  let[@inline] clamped a b =
    let sum = a + b in
    if (a lxor sum) land (b lxor sum) >= 0 then sum else if a < 0 then min_int else max_int

  let[@inline] room held w limit =
    let spare =
      if held < 0 then clamped limit (-(held + w.exposure))
      else clamped (clamped limit (-held)) (-w.exposure)
    in
    if spare < 0 then spare else clamped spare w.size

  let[@zero_alloc] [@inline always] can_buy (p @ local) ~limit = room p.position p.buy limit
  let[@zero_alloc] [@inline always] can_sell (p @ local) ~limit = room (-p.position) p.sell limit
end

(* Save each side's requests in call order. Repeating them takes a single
   pass even when the strategy lists prices out of order or more than once.
   A fill, refusal or limit cut also means we must work out the changes. *)
module Quotes = struct
  type requests = {
    mutable data : int array;
    mutable stop : int;
    mutable previous : int;
    mutable same : bool;
    mutable sum : int;
    mutable best : int;
  }

  let no_limit = -1

  type t = { bids : requests; asks : requests; mutable cap : int }

  let requests () = { data = [||]; stop = 0; previous = 0; same = true; sum = 0; best = 0 }
  let create () = { bids = requests (); asks = requests (); cap = no_limit }

  let[@inline] clear r none =
    r.previous <- r.stop;
    r.stop <- 0;
    r.sum <- 0;
    r.best <- none;
    r.same <- true

  let[@zero_alloc] request r side price lots =
    if lots > 0 && price <> no_bid && price <> no_ask then begin
      let sum = add r.sum lots and i = r.stop in
      if i = Array.length r.data then r.data <- Grow.ints_keep r.data (Int.max 8 (2 * i)) ~fill:0;
      if r.data.(i) <> price || r.data.(i + 1) <> lots then begin
        r.same <- false;
        r.data.(i) <- price;
        r.data.(i + 1) <- lots
      end;
      r.stop <- i + 2;
      r.sum <- sum;
      if better side price r.best then r.best <- price
    end

  let[@zero_alloc] bid (t @ local) ~price ~lots = request t.bids Buy price lots
  let[@zero_alloc] ask (t @ local) ~price ~lots = request t.asks Sell price lots
  let[@zero_alloc] limit (t @ local) n =
    if n < 0 then invalid_arg "Blind.Quotes.limit: negative limit";
    t.cap <- n
end

type ('e : immutable_data) strategy =
  | Strategy : ('e : immutable_data) 's.
      { start : (unit -> 's) @@ stateless portable;
        step : ('s -> 'e Past.t @ local -> quote) @@ stateless portable }
      -> 'e strategy
  | Ladder : ('e : immutable_data) 's.
      { start : (unit -> 's) @@ stateless portable;
        step : ('s -> 'e Past.t @ local -> Quotes.t @ local -> unit) @@ stateless portable }
      -> 'e strategy

let strategy ~start step = Strategy { start; step }
let ladder ~start step = Ladder { start; step }

module Fee = struct
  type t = Per_lot of float | Of_value of float
  let per_lot x = Per_lot x
  let of_value x = Of_value x
  let charge fee lots value = match fee with Per_lot rate -> rate *. lots | Of_value rate -> rate *. value
end

module Result = struct
  type t = {
    trades : int; bought : int; sold : int; taken : int; refused : int; sent : int;
    value : float; taken_value : float; cash : int; closing : int; unclosed : int;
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
   All sends precede deliveries, so a slot cannot be issued twice
   in one event. Older messages belong to a previous occupant. *)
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

(* Pool expansions allocate records in geometric batches. *)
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

(* Like the order pool, the level pool grows only by doubling. *)
let[@zero_alloc assume] [@inline never] grow_levels w =
  let a = w.levels in
  w.levels <- Stdlib.Array.init (2 * w.count) (fun i -> if i < w.count then a.(i) else level ())

let[@zero_alloc] request w price lots =
  let i = locate w price 0 in
  if i = w.count || w.levels.(i).tick <> price then begin
    if w.count = Array.length w.levels then grow_levels w;
    let l = w.levels.(w.count) in
    for j = w.count downto i + 1 do w.levels.(j) <- w.levels.(j - 1) done;
    l.tick <- price;
    w.levels.(i) <- l;
    w.count <- w.count + 1
  end;
  let l = w.levels.(i) in
  l.target <- l.target + lots

let[@inline] remove_level w i =
  let l = w.levels.(i) in
  w.count <- w.count - 1;
  for j = i to w.count - 1 do w.levels.(j) <- w.levels.(j + 1) done;
  w.levels.(w.count) <- l

let[@inline] want w l i (o : order) lots =
  o.want <- l.tick;
  o.older <- l.youngest;
  o.younger <- 0;
  if l.youngest = 0 then l.oldest <- i else w.orders.(l.youngest).younger <- i;
  l.youngest <- i;
  l.lots <- l.lots + lots

let[@inline] unwant w l (o : order) =
  if o.older = 0 then l.oldest <- o.younger else w.orders.(o.older).younger <- o.younger;
  if o.younger = 0 then l.youngest <- o.older else w.orders.(o.younger).older <- o.older

let[@zero_alloc] top_up t w event l lots =
  if w.free = 0 then grow_orders w;
  let i = w.free in
  let o = w.orders.(i) in
  w.free <- o.next;
  want w l i o lots;
  o.issued <- event;
  o.total <- lots;
  o.filled <- 0;
  o.left <- 0;
  o.born <- -1;
  o.behind <- 0;
  w.exposure <- add w.exposure lots;
  send t w event i l.tick lots

let[@zero_alloc] reduce t w event l =
  while l.lots > l.target do
    let i = l.youngest in
    let o = w.orders.(i) in
    let n = Int.min (l.lots - l.target) (o.total - o.filled) in
    l.lots <- l.lots - n;
    o.total <- o.total - n;
    if o.total = o.filled then unwant w l o;
    send t w event i l.tick o.total
  done

(* The best level from [j] on that still needs [lots], or [w.count]. *)
let[@zero_alloc] rec needing w lots j =
  if j = w.count || w.levels.(j).target - w.levels.(j).lots >= lots then j else needing w lots (j + 1)

(* Each order can move to only one price, and moves whole if any price has
   use for all of it. Cutting it to fit the first would mean a new order for
   the rest, so a ladder following the market would crumble. *)
let[@zero_alloc] move t w event =
  let first = ref 0 in
  for j = 0 to w.count - 1 do
    let l = w.levels.(j) in
    if l.target = 0 then begin
      while l.oldest <> 0 do
        let i = l.oldest in
        let o = w.orders.(i) in
        unwant w l o;
        first := needing w 1 !first;
        let left = o.total - o.filled in
        let whole = needing w left !first in
        let dest = if whole < w.count then whole else !first in
        if dest = w.count then o.total <- o.filled
        else begin
          let to_ = w.levels.(dest) in
          let keep = Int.min (to_.target - to_.lots) left in
          want w to_ i o keep;
          o.total <- o.filled + keep
        end;
        send t w event i o.want o.total
      done;
      l.lots <- 0
    end
  done

let[@inline] best_wanted w = if w.count = 0 then w.none else w.levels.(0).tick

let[@zero_alloc] change t w event room =
  for i = 0 to w.count - 1 do
    let l = w.levels.(i) in
    if l.target > 0 && l.target < l.lots then reduce t w event l
  done;
  move t w event;
  let spare = ref room in
  w.size <- 0;
  w.changed <- false;
  for i = 0 to w.count - 1 do
    let l = w.levels.(i) in
    let n = Int.min !spare (l.target - l.lots) in
    if n > 0 then top_up t w event l n;
    spare := !spare - n;
    if l.lots < l.target then w.changed <- true;
    l.target <- 0;
    w.size <- w.size + l.lots
  done;
  for i = w.count - 1 downto 0 do if w.levels.(i).lots = 0 then remove_level w i done;
  w.wanted <- best_wanted w

let[@zero_alloc] one t w event price size =
  if size > 0 then request w price size;
  change t w event max_int

(* Want no more than [room] in all, dropping the worst prices first. *)
let[@zero_alloc] trim w room =
  let left = ref room in
  for i = 0 to w.count - 1 do
    let l = w.levels.(i) in
    l.target <- Int.min l.target !left;
    left := !left - l.target
  done

let[@zero_alloc] many t w event (r : Quotes.requests) held limit =
  let same = r.same && r.stop = r.previous and limited = limit <> Quotes.no_limit in
  (* The limit has come down below what could already trade. *)
  let over = limited && Past.clamped held w.exposure > limit in
  if w.changed || over || not same then begin
    let fits = if limited then Int.max 0 (Past.clamped limit (-held)) else max_int in
    (* With no position to close, lots in flight count in full. A sum of
       opposite signs can't wrap, so take them off that. *)
    let room =
      if not limited then max_int
      else if held < 0 then Int.max 0 (Past.clamped limit (-(held + w.exposure)))
      else Int.max 0 (fits - w.exposure)
    in
    (* A repeated request can only need more lots. After a limit cut
       there is nothing to send until some room opens up. *)
    if over || not same || room > 0 then begin
      for i = 0 to r.stop / 2 - 1 do request w r.data.(2 * i) r.data.(2 * i + 1) done;
      if over then trim w fits;
      change t w event room;
      if over then w.changed <- true
    end
  end

(* Only the part still wanted changes the strategy's quote. The exchange
   can fill more while a reduction is on its way. *)
let[@zero_alloc] forget w (o : order) lots =
  let wanted = o.total - o.filled in
  if wanted > 0 then begin
    let i = locate w o.want 0 and n = Int.min lots wanted in
    let l = w.levels.(i) in
    w.changed <- true;
    w.size <- w.size - n;
    l.lots <- l.lots - n;
    if lots >= wanted then unwant w l o;
    if l.lots = 0 then begin
      remove_level w i;
      w.wanted <- best_wanted w
    end
  end

let[@inline] unlink w (o : order) =
  w.orders.(o.prev).next <- o.next;
  w.orders.(o.next).prev <- o.prev

let[@inline] retire w i (o : order) =
  o.issued <- max_int;
  o.next <- w.free;
  w.free <- i

(* Delivery is in send order, so a placement goes behind all those at
   the same price, even when they arrived after the same event. *)
let[@zero_alloc] place w i (o : order) =
  let a = w.orders in
  let prev = ref a.(0).prev in
  while !prev <> 0 && better w.side o.price a.(!prev).price do prev := a.(!prev).prev done;
  o.prev <- !prev;
  o.next <- a.(!prev).next;
  a.(!prev).next <- i;
  a.(o.next).prev <- i

(* A late auction allotment can miss a better order. At one price anything
   reaching a younger order also reaches the oldest. *)
let[@zero_alloc] schedule h w after =
  let i = ref w.orders.(0).next and price = ref w.none and fills = ref Hindsight.never in
  while !i <> 0 do
    let o = w.orders.(!i) in
    if o.price <> !price then begin
      price := o.price;
      fills := Int.min !fills (Hindsight.fill_after h ~side:w.side ~price:o.price ~at:o.born ~after)
    end;
    i := o.next
  done;
  w.fills <- !fills;
  w.stale <- false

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

(* Lots showing at [price] that the run has yet to have. *)
let[@zero_alloc] offered h w at price =
  Hindsight.size h ~at ~side:w.opposite ~price - Gone.get w.gone h ~at price

(* How many of [lots] an order for [limit] would find from [price] on. With
   [take], they are gone. *)
let[@zero_alloc] find h w at limit price lots ~take =
  let price = ref price and left = ref lots in
  while !left > 0 && crosses w limit !price do
    let n = Int.min !left (offered h w at !price) in
    if take then Gone.add w.gone h ~at !price n;
    left := !left - n;
    price := Hindsight.next h ~at ~side:w.opposite ~price:!price
  done;
  lots - !left

(* A rest can reach several of our prices. Count it separately at each,
   but don't mark it gone until everyone has had their turn. *)
let[@zero_alloc] fresh h (w : working) at price =
  let rests = Hindsight.rest_lots h ~event:at ~side:w.side ~price in
  if rests = 0 then #(0, 0)
  else
    let lots = find h w at price (Hindsight.best h ~at ~side:w.opposite) rests ~take:false in
    #(lots, rests - lots)

(* Our orders in turn, best price first. An event brings the lots its makers
   traded and those it left resting. [came] is how many of both reached an
   order, and those that rested go first. Each goes to the people ahead of the
   order, then to it, as far as its price allows. Returns the lots we trade,
   how many people were ahead of our last order at [worst] or better, and how
   many of the lots that came to rest are gone. *)
let[@zero_alloc] fill t (p : _ Past.t) w worst =
  let h = p.day.hindsight and at = p.at in
  let i = ref w.orders.(0).next and price = ref w.none in
  let available = ref 0 and stale = ref 0 in
  let used = ref 0 and people = ref 0 and ahead = ref 0 in
  let served = ref 0 and gone = ref 0 in
  while !i <> 0 do
    let o = w.orders.(!i) in
    if o.price <> !price then begin
      let #(lots, already) = fresh h w at o.price in
      available := lots;
      stale := already;
      price := o.price
    end;
    let came = Hindsight.fill_lots h ~at:o.born ~event:at ~side:w.side ~price:o.price in
    people := Int.max !people o.behind;
    if not (better w.side worst o.price) then ahead := o.behind;
    let spare = came - !stale - !used in
    let lots = Int.min o.left (Int.max 0 spare - o.behind) in
    o.fresh <- !available;
    o.spare <- spare;
    if lots > 0 then begin
      trade t p w o o.price lots ~taken:false;
      used := !used + lots
    end;
    let asked = Past.clamped !used !people in
    gone := Int.max !gone (Int.min !available (Past.clamped !gone (asked - !served)));
    served := asked;
    i := o.next
  done;
  #(!used, !ahead, !gone)

(* Of what traded ahead, the lots that came to rest displaced nobody.
   In particular, a bid at 99 should not wait because a bid at 100
   traded with a sell that came to rest at 100. *)
let[@zero_alloc] settle w gone =
  let i = ref w.orders.(0).next in
  while !i <> 0 do
    let slot = !i in
    let o = w.orders.(slot) in
    i := o.next;
    if o.left = 0 then begin
      unlink w o;
      retire w slot o
    end else begin
      (* Subtract the rests before adding any deficit to avoid overflow. *)
      let extra = Int.max 0 (gone - o.fresh) in
      let behind = o.behind - extra in
      o.behind <- if o.spare >= 0 then Int.max 0 (Int.max 0 behind - o.spare)
        else Int.max 0 (add behind (-o.spare))
    end
  done

let[@zero_alloc] passive t (p : _ Past.t) w =
  let h = p.day.hindsight and at = p.at and price = w.orders.(w.orders.(0).next).price in
  let worst = Hindsight.worst_traded h ~event:at ~side:w.side in
  let #(lots, ahead, gone) = fill t p w worst in
  if gone > 0 then ignore (find h w at price (Hindsight.best h ~at ~side:w.opposite) gone ~take:true : int);
  settle w gone;
  (* The last maker is where the queue ran out. What came to rest
     used up no maker's place. *)
  if worst <> w.none then
    Waiting.remember w.waiting h ~at worst ~least:ahead (Int.max 0 (lots - gone));
  schedule h w at

let[@zero_alloc] rec take t (p : _ Past.t) w (o : order) price post_only =
  if crosses w o.price price then begin
    let h = p.day.hindsight in
    let lots = offered h w p.at price in
    if lots > 0 then begin
      if post_only then begin
        t.refused <- add t.refused 1;
        forget w o o.left;
        w.exposure <- w.exposure - o.left;
        o.left <- 0
      end else begin
        let n = Int.min o.left lots in
        trade t p w o price n ~taken:true;
        Gone.add w.gone h ~at:p.at price n
      end
    end;
    if o.left > 0 && price <> o.price then
      take t p w o (Hindsight.next h ~at:p.at ~side:w.opposite ~price) post_only
  end

let[@zero_alloc] deliver t (p : _ Past.t) (m : message) post_only =
  let w = match m.side with Buy -> p.buy | Sell -> p.sell in
  let o = w.orders.(m.slot) in
  if m.event >= o.issued then begin
    let h = p.day.hindsight and arriving = o.born < 0 in
    let left = Int.max 0 (m.total - o.filled) in
    let placed = left > 0 && (arriving || o.price <> m.price) in
    let leaving = not arriving && (placed || left = 0) in
    let oldest = leaving && (o.prev = 0 || w.orders.(o.prev).price <> o.price) in
    if not arriving then w.exposure <- w.exposure - (o.left - left);
    if leaving then begin
      if o.behind > 0 then Waiting.remember w.waiting h ~at:p.at o.price ~least:o.behind 0;
      unlink w o
    end;
    o.left <- left;
    if placed then begin
      o.born <- p.at;
      o.price <- m.price;
      place w m.slot o;
      let #(ahead, _) = Waiting.ahead w.waiting h ~at:p.at m.price in
      o.behind <- Int.max ahead w.orders.(o.prev).behind;
      take t p w o (Hindsight.best h ~side:w.opposite ~at:p.at) post_only;
      if o.left = 0 then unlink w o
    end;
    if o.left = 0 then retire w m.slot o;
    if oldest then w.stale <- true
    else if placed && o.left > 0 && not w.stale && (o.prev = 0 || w.orders.(o.prev).price <> o.price) then
      w.fills <- Int.min w.fills (Hindsight.fill_after h ~side:w.side ~price:o.price ~at:p.at ~after:p.at)
  end

(* Cash from closing the position, and the lots it could only guess at. *)
let[@zero_alloc] closing (p : _ Past.t) last =
  let long = p.position > 0 in
  let w = if long then p.sell else p.buy in
  let h = p.day.hindsight and at = p.at in
  let[@inline] amount price lots = multiply (if long then price else -price) lots in
  let rec local_ walk left cash last price =
    if left = 0 then #(cash, 0)
    else if price = min_int || price = max_int then #(add cash (amount last left), left)
    else
      let n = Int.min left (offered h w at price) in
      walk (left - n) (add cash (amount price n)) (if n > 0 then price else last)
        (Hindsight.next h ~at ~side:w.opposite ~price)
  in
  if p.position = 0 then #(0, 0)
  else walk (abs p.position) 0 last (Hindsight.best h ~at ~side:w.opposite) [@nontail]

let[@zero_alloc] [@inline always] single t buy sell i #{ bid; bid_size; ask; ask_size } =
  let[@inline always] active price size = size > 0 && price <> no_bid && price <> no_ask in
  let bid = if active bid bid_size then bid else no_bid in
  let ask = if active ask ask_size then ask else no_ask in
  if bid >= ask then invalid_arg "Blind.run: bid at or above ask";
  let bid_size = if bid = no_bid then 0 else bid_size in
  let ask_size = if ask = no_ask then 0 else ask_size in
  if bid <> buy.wanted || bid_size <> buy.size then one t buy i bid bid_size;
  if ask <> sell.wanted || ask_size <> sell.size then one t sell i ask ask_size

let[@zero_alloc] submit t (p : _ Past.t) (q : Quotes.t) =
  if q.bids.best >= q.asks.best then invalid_arg "Blind.run: bid at or above ask";
  many t p.buy p.at q.bids p.position q.cap;
  many t p.sell p.at q.asks (-p.position) q.cap

let run ?log (day : _ Day.t) ~delay ~post_only strategy =
  if delay < 0 then invalid_arg "Blind.run: negative delay";
  (match log with None -> () | Some (log : Log.t) -> log.n <- 0);
  let { Day.first; stop; times; _ } = day in
  let buy = working Buy Sell no_bid and sell = working Sell Buy no_ask in
  let p = { Past.day; at = first; position = 0; cash = 0; buy; sell } in
  let t = { log; messages = [|message (); message ()|]; head = 0; sent = 0; trades = 0;
            bought = 0; sold = 0; taken = 0; refused = 0; last = 0; flags = 0; event = -1;
            value = #0.; taken_value = #0. } in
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
  let[@inline always] replay step =
    for i = first to stop - 1 do
      p.at <- i;
      if buy.fills = i then passive t p buy;
      if sell.fills = i then passive t p sell;
      step i;
      if t.head < t.sent then begin
        arrive i;
        if buy.stale then schedule day.hindsight buy i;
        if sell.stale then schedule day.hindsight sell i
      end
    done
  in
  (match strategy with
   | Strategy s ->
       let state = s.start () in
       replay (fun [@inline always] i -> single t buy sell i (s.step state p))
   | Ladder s ->
       let state = s.start () and q = Quotes.create () in
       replay (fun [@inline always] _ ->
           Quotes.clear q.bids no_bid;
           Quotes.clear q.asks no_ask;
           q.cap <- Quotes.no_limit;
           s.step state p q;
           submit t p q));
  let #(closing, unclosed) = closing p t.last in
  { Result.trades = t.trades; bought = t.bought; sold = t.sold; taken = t.taken; refused = t.refused;
    sent = t.sent; cash = p.cash; closing; unclosed;
    value = Float_u.to_float t.value; taken_value = Float_u.to_float t.taken_value }

let test ?log (Sealed.Sealed day @ once) ~delay ~post_only strategy = run ?log day ~delay ~post_only strategy
