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

let grow_history times seen e =
  let n = Array.length times in
  let size = Int.max 16 (2 * n) in
  let copy = Array.make size e in
  Stdlib.Array.blit seen 0 copy 0 n;
  #(Colstore.Grow.ints_keep times size ~fill:0, copy)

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
      let #(times, seen) = grow_history t.times t.seen e in
      t.times <- times;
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

module Past = struct
  type ('e : immutable_data) t = {
    mutable times : int array;
    mutable seen : 'e array;
    mutable at : int;
    orders : Working.t @@ global;
  }

  (* Invariant: whenever [p] is lent to a strategy or queried by [run],
     [0 <= p.at < Array.length p.times = Array.length p.seen]. *)
  let[@zero_alloc] [@inline] event (p @ local) = p.at
  let[@zero_alloc] [@inline] time (p @ local) = Array.unsafe_get p.times p.at
  let[@zero_alloc] [@inline] seen (p @ local) = Array.unsafe_get p.seen p.at

  let[@zero_alloc] ago (p @ local) n =
    if n < 0 || n > p.at then invalid_arg "Blind.Past.ago";
    p.seen.(p.at - n)

  let[@zero_alloc] as_of (p @ local) ~time =
    if time > p.times.(p.at) then invalid_arg "Blind.Past.as_of: later than now";
    p.seen.(Int.max 0 (search p.times (p.at + 1) time ~ties:true - 1))

  let[@zero_alloc] [@inline] position (p @ local) = Working.position p.orders
  let[@zero_alloc] [@inline] cash (p @ local) = Working.cash p.orders
  let[@zero_alloc] [@inline] bid (p @ local) = Working.best p.orders Buy
  let[@zero_alloc] [@inline] ask (p @ local) = Working.best p.orders Sell
  let[@zero_alloc] [@inline] bid_size (p @ local) = Working.wanted p.orders Buy
  let[@zero_alloc] [@inline] ask_size (p @ local) = Working.wanted p.orders Sell
  let[@zero_alloc] bid_at (p @ local) ~price = Working.wanted_at p.orders Buy ~price
  let[@zero_alloc] ask_at (p @ local) ~price = Working.wanted_at p.orders Sell ~price

  (* A limit near [max_int] means no limit, so stop there. *)
  let[@inline] clamped a b =
    let sum = a + b in
    if (a lxor sum) land (b lxor sum) >= 0 then sum else if a < 0 then min_int else max_int

  let[@inline] room held exposure size limit =
    let spare =
      if held < 0 then clamped limit (-(held + exposure))
      else clamped (clamped limit (-held)) (-exposure)
    in
    if spare < 0 then spare else clamped spare size

  let[@zero_alloc] [@inline always] can_buy (p @ local) ~limit =
    room (position p) (Working.could_buy p.orders) (bid_size p) limit

  let[@zero_alloc] [@inline always] can_sell (p @ local) ~limit =
    room (-(position p)) (Working.could_sell p.orders) (ask_size p) limit
end

module Quotes = struct
  type t = { orders : Working.t @@ global; mutable cap : int }

  let[@zero_alloc] bid (t @ local) ~price ~lots = Working.want t.orders Buy ~price ~lots
  let[@zero_alloc] ask (t @ local) ~price ~lots = Working.want t.orders Sell ~price ~lots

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

(* What the exchange knows. Slot 0 links the ends of its queue, best price
   first, then oldest. An order goes at its Working.slot plus one. *)
type order = {
  mutable next : int;
  mutable prev : int;
  mutable id : int;
  mutable total : int;
  mutable left : int;
  mutable born : int;
  mutable behind : int;  (* lots that must reach it first *)
  mutable price : int;
  mutable fresh : int;  (* lots that came to rest in the current event *)
  mutable spare : int;  (* lots that reached it less those we already traded *)
}

let empty () = { next = 0; prev = 0; id = 0; total = 0; left = 0; born = 0; behind = 0; price = 0; fresh = 0; spare = 0 }

type queue = {
  side : Hindsight.side;
  opposite : Hindsight.side;
  none : int;
  gone : Gone.t;
  waiting : Waiting.t;
  mutable orders : order array;
  mutable fills : int;  (* the next event that reaches one of [orders] *)
  mutable stale : bool;  (* [fills] needs working out again *)
}

let queue side opposite none =
  { side; opposite; none; gone = Gone.create opposite; waiting = Waiting.create side;
    orders = [|empty (); empty ()|]; fills = Hindsight.never; stale = false }

(* A single message ring preserves send order even when times repeat. *)
type message = {
  mutable event : int;
  mutable id : int;
  mutable slot : int;
  mutable is_new : bool;
  mutable price : int;
  mutable total : int;
}

let message () = { event = 0; id = 0; slot = 0; is_new = false; price = 0; total = 0 }

type tally = {
  hindsight : Hindsight.t;
  buy : queue;
  sell : queue;
  log : Log.t option;
  mutable messages : message array;
  mutable head : int;
  mutable sent : int;
  mutable trades : int;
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

let[@zero_alloc assume] [@inline never] grow_orders w i =
  let a = w.orders in
  let n = Array.length a in
  w.orders <- Stdlib.Array.init (Int.max (i + 1) (2 * n)) (fun j -> if j < n then a.(j) else empty ())

let[@inline] message_at t i = t.messages.(i land (Array.length t.messages - 1))

let[@zero_alloc] send t (p : _ Past.t) =
  while Working.unsent p.orders > 0 do
    if t.sent - t.head = Array.length t.messages then grow_messages t;
    let #{ Working.id; action; price; total; _ } = Working.take p.orders in
    let m = message_at t t.sent in
    m.event <- p.at;
    m.id <- id;
    m.slot <- Working.slot p.orders id + 1;
    m.is_new <- action = New;
    m.price <- price;
    m.total <- total;
    t.sent <- add t.sent 1
  done

let[@inline] unlink w (o : order) =
  w.orders.(o.prev).next <- o.next;
  w.orders.(o.next).prev <- o.prev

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

let[@zero_alloc] trade t (p : _ Past.t) (w : queue) (o : order) price lots ~taken =
  let buy = w.side = Buy in
  Working.filled p.orders o.id ~price ~lots;
  let value = abs_float (float_of_int price *. float_of_int lots) in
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
  o.left <- o.left - lots;
  if o.left = 0 then Working.closed p.orders o.id

let[@inline] crosses (w : queue) limit price = match w.side with Buy -> price <= limit | Sell -> price >= limit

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
let[@zero_alloc] fresh h (w : queue) at price =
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
  let h = t.hindsight and at = p.at in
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
    let o = w.orders.(!i) in
    i := o.next;
    if o.left = 0 then unlink w o
    else begin
      (* Subtract the rests before adding any deficit to avoid overflow. *)
      let extra = Int.max 0 (gone - o.fresh) in
      let behind = o.behind - extra in
      o.behind <- if o.spare >= 0 then Int.max 0 (Int.max 0 behind - o.spare)
        else Int.max 0 (add behind (-o.spare))
    end
  done

let[@zero_alloc] passive t (p : _ Past.t) w =
  let h = t.hindsight and at = p.at and price = w.orders.(w.orders.(0).next).price in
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
    let h = t.hindsight in
    let lots = offered h w p.at price in
    if lots > 0 then begin
      if post_only then begin
        t.refused <- add t.refused 1;
        Working.closed p.orders o.id;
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

(* Messages about an order that has finished come too late, even if
   another has its slot by now. *)
let[@zero_alloc] deliver t (p : _ Past.t) (m : message) post_only =
  let w = match Working.side m.id with Buy -> t.buy | Sell -> t.sell in
  if m.slot >= Array.length w.orders then grow_orders w m.slot;
  let o = w.orders.(m.slot) in
  if m.is_new || (o.id = m.id && o.left > 0) then begin
    let h = t.hindsight in
    (* Lots traded already count towards the total. *)
    let left = if m.is_new then m.total else Int.max 0 (m.total - (o.total - o.left)) in
    if left = 0 then Working.closed p.orders m.id
    else Working.accepted p.orders m.id ~price:m.price ~left;
    let placed = left > 0 && (m.is_new || o.price <> m.price) in
    let leaving = not m.is_new && (placed || left = 0) in
    let oldest = leaving && (o.prev = 0 || w.orders.(o.prev).price <> o.price) in
    if leaving then begin
      if o.behind > 0 then Waiting.remember w.waiting h ~at:p.at o.price ~least:o.behind 0;
      unlink w o
    end;
    o.total <- m.total;
    o.left <- left;
    if placed then begin
      o.id <- m.id;
      o.born <- p.at;
      o.price <- m.price;
      place w m.slot o;
      let #(ahead, _) = Waiting.ahead w.waiting h ~at:p.at m.price in
      o.behind <- Int.max ahead w.orders.(o.prev).behind;
      take t p w o (Hindsight.best h ~side:w.opposite ~at:p.at) post_only;
      if o.left = 0 then unlink w o
    end;
    if oldest then w.stale <- true
    else if placed && o.left > 0 && not w.stale && (o.prev = 0 || w.orders.(o.prev).price <> o.price) then
      w.fills <- Int.min w.fills (Hindsight.fill_after h ~side:w.side ~price:o.price ~at:p.at ~after:p.at)
  end

(* Cash from closing the position, and the lots it could only guess at. *)
let[@zero_alloc] closing t (p : _ Past.t) =
  let position = Past.position p in
  let long = position > 0 in
  let w = if long then t.sell else t.buy in
  let h = t.hindsight and at = p.at in
  let[@inline] amount price lots = multiply (if long then price else -price) lots in
  let rec local_ walk left cash last price =
    if left = 0 then #(cash, 0)
    else if price = min_int || price = max_int then #(add cash (amount last left), left)
    else
      let n = Int.min left (offered h w at price) in
      walk (left - n) (add cash (amount price n)) (if n > 0 then price else last)
        (Hindsight.next h ~at ~side:w.opposite ~price)
  in
  if position = 0 then #(0, 0)
  else walk (abs position) 0 t.last (Hindsight.best h ~at ~side:w.opposite) [@nontail]

let[@zero_alloc] single orders limit #{ bid; bid_size; ask; ask_size } =
  Working.want orders Buy ~price:bid ~lots:bid_size;
  Working.want orders Sell ~price:ask ~lots:ask_size;
  Working.update orders ~limit

let tighter limit cap =
  if limit = Working.no_limit then cap
  else if cap = Working.no_limit then limit
  else Int.min limit cap

let steps (p : _ Past.t) ~limit = function
  | Strategy s ->
      let state = s.start () in
      fun () -> single p.orders limit (s.step state p)
  | Ladder s ->
      let state = s.start () and q = { Quotes.orders = p.orders; cap = Working.no_limit } in
      fun () ->
        q.cap <- Working.no_limit;
        s.step state p q;
        Working.update p.orders ~limit:(tighter limit q.cap)

module Live = struct
  type ('e : immutable_data) t = { past : 'e Past.t; step : unit -> unit }

  let start strategy orders ~limit =
    if limit < Working.no_limit then invalid_arg "Blind.Live.start: negative limit";
    Working.discard orders;
    let past = { Past.orders; times = [||]; seen = [||]; at = -1 } in
    { past; step = steps past ~limit strategy }

  let see t ~time e =
    let p = t.past in
    if p.at >= 0 && time < p.times.(p.at) then invalid_arg "Blind.Live.see: time ran backwards";
    let i = p.at + 1 in
    if i = Array.length p.times then begin
      let #(times, seen) = grow_history p.times p.seen e in
      p.times <- times;
      p.seen <- seen
    end;
    p.times.(i) <- time;
    p.seen.(i) <- e;
    p.at <- i;
    try t.step () with exn ->
      Working.discard p.orders;
      raise exn
end

let run ?log (day : _ Day.t) ~delay ~post_only strategy =
  if delay < 0 then invalid_arg "Blind.run: negative delay";
  (match log with None -> () | Some (log : Log.t) -> log.n <- 0);
  let { Day.first; stop; times; seen; hindsight } = day in
  let orders = Working.create () in
  let buy = queue Buy Sell no_bid and sell = queue Sell Buy no_ask in
  let p = { Past.times; seen; at = first; orders } in
  let t = { hindsight; buy; sell; log; messages = [|message (); message ()|]; head = 0; sent = 0;
            trades = 0; taken = 0; refused = 0; last = 0; flags = 0; event = -1;
            value = #0.; taken_value = #0. } in
  let rec arrive i =
    let m = message_at t t.head in
    let sent = Array.unsafe_get times m.event in
    if sent <= max_int - delay &&
       (if i + 1 = stop then sent + delay <= Array.unsafe_get times i else sent + delay < Array.unsafe_get times (i + 1)) then begin
      deliver t p m post_only;
      t.head <- t.head + 1;
      if t.head < t.sent then arrive i
    end
  in
  (match strategy with
   | Strategy s ->
       let state = s.start () in
       for i = first to stop - 1 do
         p.at <- i;
         if buy.fills = i then passive t p buy;
         if sell.fills = i then passive t p sell;
         let #{ bid; bid_size; ask; ask_size } = s.step state p in
         Working.want orders Buy ~price:bid ~lots:bid_size;
         Working.want orders Sell ~price:ask ~lots:ask_size;
         Working.update orders ~limit:Working.no_limit;
         if Working.unsent orders > 0 then send t p;
         if t.head < t.sent then begin
           arrive i;
           if buy.stale then schedule hindsight buy i;
           if sell.stale then schedule hindsight sell i
         end
       done
   | Ladder s ->
       let state = s.start () and q = { Quotes.orders; cap = Working.no_limit } in
       for i = first to stop - 1 do
         p.at <- i;
         if buy.fills = i then passive t p buy;
         if sell.fills = i then passive t p sell;
         q.cap <- Working.no_limit;
         s.step state p q;
         Working.update orders ~limit:q.cap;
         if Working.unsent orders > 0 then send t p;
         if t.head < t.sent then begin
           arrive i;
           if buy.stale then schedule hindsight buy i;
           if sell.stale then schedule hindsight sell i
         end
       done);
  let #(closing, unclosed) = closing t p in
  { Result.trades = t.trades; bought = Working.bought orders; sold = Working.sold orders;
    taken = t.taken; refused = t.refused; sent = t.sent; cash = Past.cash p; closing; unclosed;
    value = Float_u.to_float t.value; taken_value = Float_u.to_float t.taken_value }

let test ?log (Sealed.Sealed day @ once) ~delay ~post_only strategy = run ?log day ~delay ~post_only strategy
