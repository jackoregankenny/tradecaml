open Pure

module Grow = Colstore.Grow

type side = Buy | Sell
type action = New | Reduce | Move | Cancel
type message = #{ id : int; action : action; side : side; price : int; total : int }

let no_limit = -1
let[@inline] valid p = p <> min_int && p <> max_int
let[@zero_alloc] side id = if id land 1 = 0 then Buy else Sell
let[@inline] better side a b = match side with Buy -> a > b | Sell -> a < b

type level = {
  mutable tick : int; mutable lots : int; mutable target : int;
  mutable oldest : int; mutable youngest : int;
}

(* The first [stop] entries of [requests] are the wants so far, and [previous]
   how many there were at the last update. [same] says they match those, and
   that nothing but fewer lots has happened to the orders since. [short] says
   that some lots wanted then have no order. *)
type book = {
  side : side; none : int;
  mutable levels : level array; mutable length : int;
  mutable size : int; mutable exposure : int;
  mutable requests : int array; mutable stop : int; mutable previous : int;
  mutable sum : int; mutable top : int; mutable same : bool; mutable short : bool;
}

(* Keep both places in the queue. A refused move restores the exchange's
   price and turn, even if other orders have joined there since. *)
type order = {
  mutable id : int; mutable prev : int; mutable next : int;
  mutable price : int; mutable turn : int; mutable left : int; mutable traded : int;
  mutable level : level; mutable rank : int; mutable lots : int;
  mutable older : int; mutable younger : int;
  mutable first : int; mutable last : int; mutable waiting : int;
  mutable outgoing : int; mutable queued : int; mutable stale : int;
  mutable largest : int; mutable possible : int;
}

type pending = {
  mutable action : action; mutable price : int; mutable total : int;
  mutable turn : int; mutable after : int;
}

type t = {
  bids : book; asks : book;
  mutable orders : order array; mutable free : int; mutable count : int;
  mutable ids : int array; mutable issued : int; mutable turn : int;
  mutable messages : pending array; mutable spare : int;
  mutable queue : int array; mutable head : int; mutable tail : int; mutable unsent : int;
  mutable bought : int; mutable sold : int; mutable cash : float#;
}

let level () = { tick = 0; lots = 0; target = 0; oldest = 0; youngest = 0 }
let book side none =
  { side; none; levels = [||]; length = 0; size = 0; exposure = 0;
    requests = [||]; stop = 0; previous = 0; sum = 0; top = none; same = true; short = false }

let order level next =
  { id = 0; prev = 0; next; price = 0; turn = 0; left = 0; traded = 0;
    level; rank = 0; lots = 0; older = 0; younger = 0; first = 0; last = 0;
    waiting = 0; outgoing = 0; queued = 0; stale = 0; largest = 0; possible = 0 }

let pending after = { action = New; price = 0; total = 0; turn = 0; after }

let create () =
  { bids = book Buy min_int; asks = book Sell max_int;
    orders = [|order (level ()) 0|]; free = 0; count = 0; ids = [|0|]; issued = 1; turn = 0;
    messages = [|pending 0|]; spare = 0; queue = [||]; head = 0; tail = 0; unsent = 0;
    bought = 0; sold = 0; cash = #0. }

let[@zero_alloc] [@inline] position t = t.bought - t.sold
let[@zero_alloc] [@inline] bought t = t.bought
let[@zero_alloc] [@inline] sold t = t.sold

(* A float holds every whole number up to 2^53, and an int in JavaScript only
   up to 2^31. After more than that [cash] is nan, which fails here. *)
let[@zero_alloc] cash t =
  let cash = Float_u.to_float t.cash in
  if Float.(cash >= of_int min_int && cash <= of_int max_int) then int_of_float cash
  else invalid_arg "Working.cash: exceeds int range"

let[@zero_alloc] [@inline] could_buy t = t.bids.exposure
let[@zero_alloc] [@inline] could_sell t = t.asks.exposure
let[@zero_alloc] [@inline] count t = t.count
let[@zero_alloc] [@inline] unsent t = t.unsent
let[@inline] on t = function Buy -> t.bids | Sell -> t.asks
let[@zero_alloc] [@inline] wanted t side = (on t side).size

let[@zero_alloc] [@inline] best t side =
  let b = on t side in
  if b.length = 0 then b.none else b.levels.(0).tick

let rec locate b price i =
  if i = b.length || not (better b.side b.levels.(i).tick price) then i else locate b price (i + 1)

let[@zero_alloc] wanted_at t side ~price =
  let b = on t side in
  let i = locate b price 0 in
  if i < b.length && b.levels.(i).tick = price then b.levels.(i).lots else 0

let[@zero_alloc assume] [@inline never] grow a size make =
  let n = Array.length a in
  let b = Array.make size (make n) in
  Array.blit a 0 b 0 n;
  for i = n + 1 to size - 1 do b.(i) <- make i done;
  b

let ensure b price =
  let i = locate b price 0 in
  if i = b.length || b.levels.(i).tick <> price then begin
    if b.length = Array.length b.levels then
      b.levels <- grow b.levels (Int.max 1 (2 * b.length)) (fun _ -> level ());
    let l = b.levels.(b.length) in
    for j = b.length downto i + 1 do b.levels.(j) <- b.levels.(j - 1) done;
    l.tick <- price;
    b.levels.(i) <- l;
    b.length <- b.length + 1
  end;
  b.levels.(i)

let remove_level b i =
  let l = b.levels.(i) in
  b.length <- b.length - 1;
  for j = i to b.length - 1 do b.levels.(j) <- b.levels.(j + 1) done;
  b.levels.(b.length) <- l

(* Two live numbers differing in the low bits still differ after doubling.
   Slot zero links the ends of the list in issue order. *)
let[@inline] bucket t n = n land (Array.length t.ids - 1)

let[@zero_alloc assume] [@inline never] grow_orders t =
  let n = Int.max 1 (2 * t.count) in
  t.orders <- grow t.orders (n + 1) (fun i -> order t.orders.(0).level (if i = n then 0 else i + 1));
  t.free <- t.count + 1;
  t.ids <- Grow.ints (2 * n);
  for i = 1 to t.count do t.ids.(bucket t (t.orders.(i).id lsr 1)) <- i done

let[@inline] lookup t id =
  let i = t.ids.(bucket t (id lsr 1)) in
  if t.orders.(i).id = id then i else 0

let known t id error =
  if id < 2 || id > t.issued then invalid_arg error;
  lookup t id

let[@zero_alloc] live t id = lookup t id <> 0

let require t id error =
  let i = lookup t id in
  if i = 0 then invalid_arg error;
  i

let[@zero_alloc] slot t id = require t id "Working.slot: not live" - 1
let[@zero_alloc] price t id = t.orders.(require t id "Working.price: not live").price
let[@zero_alloc] left t id = t.orders.(require t id "Working.left: not live").left
let[@zero_alloc] traded t id = t.orders.(require t id "Working.traded: not live").traded
let[@zero_alloc] could_trade t id = t.orders.(require t id "Working.could_trade: not live").possible
let[@zero_alloc] unanswered t id = t.orders.(require t id "Working.unanswered: not live").waiting

let iter t (f @ local) =
  let i = ref t.orders.(0).next in
  while !i <> 0 do
    let o = t.orders.(!i) in
    i := o.next;
    f o.id
  done

(* The ring holds slots. Clearing a slot leaves its first [stale] entries
   to be skipped, even if the slot has since been used again. *)
let[@inline] skip o =
  if o.stale = 0 then false else begin o.stale <- o.stale - 1; true end

let[@inline] offset t k = k land (Array.length t.queue - 1)

let[@zero_alloc] make_room t =
  let n = Array.length t.queue in
  if t.unsent > n / 2 || n = 0 then begin
    t.queue <- Grow.ints_keep t.queue (Int.max 2 (2 * n)) ~fill:0;
    let start = t.head land (n - 1) in
    Grow.blit_ints t.queue 0 t.queue n start;
    t.head <- start;
    t.tail <- start + n
  end else begin
    t.tail <- t.head;
    for k = 0 to n - 1 do
      let i = t.queue.(offset t (t.head + k)) in
      if not (skip t.orders.(i)) then begin
        t.queue.(offset t t.tail) <- i;
        t.tail <- t.tail + 1
      end
    done
  end

let[@zero_alloc] rec take t =
  if t.unsent = 0 then invalid_arg "Working.take: nothing to send";
  let o = t.orders.(t.queue.(offset t t.head)) in
  t.head <- t.head + 1;
  if skip o then take t
  else
    let m = t.messages.(o.outgoing) in
    o.outgoing <- m.after;
    o.queued <- o.queued - 1;
    t.unsent <- t.unsent - 1;
    #{ id = o.id; action = m.action; side = side o.id; price = m.price; total = m.total }

let[@zero_alloc assume] [@inline never] grow_messages t =
  let n = Array.length t.messages in
  t.messages <- grow t.messages (2 * n) (fun i -> pending ((i + 1) land (2 * n - 1)));
  t.spare <- n

let[@zero_alloc] send t i action price total =
  if t.spare = 0 then grow_messages t;
  if t.tail - t.head = Array.length t.queue then make_room t;
  t.queue.(offset t t.tail) <- i;
  t.tail <- t.tail + 1;
  let j = t.spare and a = t.messages and o = t.orders.(i) in
  let m = a.(j) in
  t.spare <- m.after;
  m.action <- action; m.price <- price; m.total <- total;
  m.turn <- t.turn; m.after <- 0;
  if o.first = 0 then o.first <- j else a.(o.last).after <- j;
  o.last <- j;
  o.waiting <- o.waiting + 1;
  (* A fill or drop can answer New on its own. Keep the maximum of
     everything after it so that answer needn't walk the queue. *)
  if action <> New then o.largest <- Int.max o.largest total;
  if o.outgoing = 0 then o.outgoing <- j;
  o.queued <- o.queued + 1;
  t.unsent <- t.unsent + 1

let[@inline] pop t o =
  let j = o.first in
  let m = t.messages.(j) in
  o.first <- m.after;
  o.waiting <- o.waiting - 1;
  m.after <- t.spare;
  t.spare <- j

let clear t (o : order) =
  o.stale <- o.stale + o.queued;
  t.unsent <- t.unsent - o.queued;
  o.queued <- 0; o.outgoing <- 0;
  if o.first <> 0 then begin
    t.messages.(o.last).after <- t.spare;
    t.spare <- o.first;
    o.first <- 0; o.waiting <- 0
  end;
  o.largest <- 0

let[@inline] expose b o lots =
  b.exposure <- b.exposure - o.possible + lots;
  o.possible <- lots

let check b o lots error =
  if lots > max_int - o.traded || lots > max_int - (b.exposure - o.possible) then invalid_arg error

let leave t l (o : order) =
  if o.older = 0 then l.oldest <- o.younger else t.orders.(o.older).younger <- o.younger;
  if o.younger = 0 then l.youngest <- o.older else t.orders.(o.younger).older <- o.older

let join t l i rank =
  let a = t.orders and o = t.orders.(i) in
  let prev = ref l.youngest in
  while !prev <> 0 && a.(!prev).rank > rank do prev := a.(!prev).older done;
  o.older <- !prev;
  o.younger <- if !prev = 0 then l.oldest else a.(!prev).younger;
  if !prev = 0 then l.oldest <- i else a.(!prev).younger <- i;
  if o.younger = 0 then l.youngest <- i else a.(o.younger).older <- i

let set t b i l rank lots ~prune =
  let o = t.orders.(i) in
  if o.level != l || rank <> o.rank || lots = 0 || o.lots = 0 then begin
    if o.lots > 0 then leave t o.level o;
    if lots > 0 then join t l i rank
  end;
  b.size <- b.size - o.lots + lots;
  let old = o.level in
  old.lots <- old.lots - o.lots;
  l.lots <- l.lots + lots;
  (* During update the price list must stay put until all the moves are done. *)
  if prune && o.lots > 0 && old.lots = 0 then remove_level b (locate b old.tick 0);
  o.level <- l; o.rank <- rank; o.lots <- lots

let retire t b i =
  let a = t.orders and o = t.orders.(i) in
  if o.lots > 0 then begin
    b.short <- true;
    set t b i o.level o.rank 0 ~prune:true
  end;
  expose b o 0;
  clear t o;
  t.ids.(bucket t (o.id lsr 1)) <- 0;
  a.(o.prev).next <- o.next;
  a.(o.next).prev <- o.prev;
  o.next <- t.free;
  t.free <- i;
  t.count <- t.count - 1

let top_up t b l lots =
  if t.free = 0 then grow_orders t;
  let n = ref ((t.issued lsr 1) + 1) in
  while t.ids.(bucket t !n) <> 0 do incr n done;
  let a = t.orders and i = t.free in
  let o = a.(i) in
  t.ids.(bucket t !n) <- i;
  t.issued <- 2 * !n + (if b.side = Buy then 0 else 1);
  t.turn <- t.turn + 1;
  t.free <- o.next;
  o.next <- 0; o.prev <- a.(0).prev;
  a.(o.prev).next <- i;
  a.(0).prev <- i;
  t.count <- t.count + 1;
  o.id <- t.issued;
  o.price <- l.tick; o.turn <- t.turn;
  o.left <- 0; o.traded <- 0;
  expose b o lots;
  set t b i l o.turn lots ~prune:false;
  send t i New l.tick lots;
  o.id

let[@zero_alloc] place t side ~price ~lots =
  if lots <= 0 || not (valid price) then invalid_arg "Working.place: invalid price or lots";
  let b = on t side in
  if lots > max_int - b.exposure then invalid_arg "Working.place: too many lots";
  if t.count >= (max_int lsr 1) - (t.issued lsr 1) || t.turn = max_int then
    invalid_arg "Working.place: no more ids or turns";
  b.same <- false;
  top_up t b (ensure b price) lots

let amend t b i l lots ~prune =
  let o = t.orders.(i) in
  let action = if lots = 0 then Cancel else if l == o.level && lots < o.lots then Reduce else Move in
  t.turn <- t.turn + 1;
  expose b o (Int.max lots o.possible);
  set t b i l (if action = Move then t.turn else o.rank) lots ~prune;
  send t i action l.tick (o.traded + lots)

let[@zero_alloc] change t id ~price ~lots =
  if lots < 0 || not (valid price) then invalid_arg "Working.change: invalid price or lots";
  let i = known t id "Working.change: unknown id" in
  if i <> 0 then begin
    let o = t.orders.(i) and b = on t (side id) in
    if lots <> o.lots || (lots > 0 && price <> o.level.tick) then begin
      check b o lots "Working.change: too many lots";
      if t.turn = max_int then invalid_arg "Working.change: no more turns";
      b.same <- false;
      amend t b i (if lots = 0 then o.level else ensure b price) lots ~prune:true
    end
  end

let[@zero_alloc] [@inline never] grow_requests b i =
  b.requests <- Grow.ints_keep b.requests (Int.max 4 (2 * i)) ~fill:0

(* Compare in call order, so that asking for the same again is one pass.
   [b.requests] has even length and [b.stop] is even, so after growth
   [i] and [i + 1] are in bounds. *)
let[@zero_alloc] [@inline always] want t side ~price ~lots =
  if lots > 0 && valid price then begin
    let b = on t side in
    let sum = b.sum + lots and i = b.stop in
    if sum < 0 then invalid_arg "Working.want: too many lots";
    if i = Array.length b.requests then grow_requests b i;
    let req = b.requests in
    if Array.unsafe_get req i <> price || Array.unsafe_get req (i + 1) <> lots then begin
      b.same <- false;
      Array.unsafe_set req i price;
      Array.unsafe_set req (i + 1) lots
    end;
    b.stop <- i + 2;
    b.sum <- sum;
    if better side price b.top then b.top <- price
  end

let[@inline] reset b =
  b.stop <- 0;
  b.sum <- 0;
  b.top <- b.none

let[@zero_alloc] discard t =
  reset t.bids;
  reset t.asks

let rec needing b lots j =
  if j = b.length || b.levels.(j).target - b.levels.(j).lots >= lots then j else needing b lots (j + 1)

let[@inline] unbounded held limit = limit = no_limit || (held < 0 && limit > max_int + held)
let[@inline] capacity held limit = if unbounded held limit then max_int else Int.max 0 (limit - held)

(* Repeating a request can only need more lots, so there is nothing to do
   until some room opens up. *)
let[@inline] due b capacity =
  not b.same || b.stop <> b.previous || b.exposure > capacity || (b.short && b.exposure < capacity)

let[@inline never] manage t b capacity =
  for i = 0 to b.stop / 2 - 1 do
    let l = ensure b b.requests.(2 * i) in
    l.target <- l.target + b.requests.(2 * i + 1)
  done;
  (* Only displace a wanted order when already over the limit. *)
  let left = ref (if b.exposure > capacity then capacity else max_int) in
  for j = 0 to b.length - 1 do
    let l = b.levels.(j) in
    l.target <- Int.min l.target !left;
    left := !left - l.target;
    if l.target > 0 then
      while l.lots > l.target do
        let i = l.youngest in
        amend t b i l ~prune:false (Int.max 0 (t.orders.(i).lots - (l.lots - l.target)))
      done
  done;
  let first = ref 0 in
  for j = 0 to b.length - 1 do
    let l = b.levels.(j) in
    if l.target = 0 then
      while l.oldest <> 0 do
        let i = l.oldest in
        let lots = t.orders.(i).lots in
        first := needing b 1 !first;
        let whole = needing b lots !first in
        if !first = b.length then amend t b i l 0 ~prune:false
        else
          let dest = b.levels.(if whole < b.length then whole else !first) in
          amend t b i dest ~prune:false (Int.min lots (dest.target - dest.lots))
      done
  done;
  for j = 0 to b.length - 1 do
    let l = b.levels.(j) in
    let extra = Int.min (capacity - b.exposure) (l.target - l.lots) in
    if extra > 0 then ignore (top_up t b l extra : int);
    l.target <- 0
  done;
  b.same <- true;
  b.short <- b.size < b.sum;
  b.previous <- b.stop;
  for j = b.length - 1 downto 0 do if b.levels.(j).lots = 0 then remove_level b j done

(* A limit bounds what could trade, unless closing a position leaves more
   than [max_int] lots of room. Otherwise allow for every request. *)
let overflow b held limit = unbounded held limit && b.sum > max_int - b.exposure

(* Allow one message per order or request. Before each doubling we may skip the
   numbers of all live orders. The full tables before the last doubling held
   fewer than twice [turns] orders in all. *)
let exhausted t =
  let requests = (t.bids.stop + t.asks.stop) / 2 in
  let turns = t.count + requests in
  turns > max_int - t.turn || (requests > 0 && turns > ((max_int lsr 1) - (t.issued lsr 1)) / 3)

let[@inline never] refuse_update t error =
  discard t;
  invalid_arg error

let[@zero_alloc] [@inline] update t ~limit =
  let b = t.bids and a = t.asks in
  let held = position t in
  let buy = capacity held limit and sell = capacity (-held) limit in
  let bids = due b buy and asks = due a sell in
  if limit < no_limit then refuse_update t "Working.update: negative limit";
  if b.top >= a.top then refuse_update t "Working.update: bid at or above ask";
  if bids || asks then begin
    if (bids && overflow b held limit) || (asks && overflow a (-held) limit) || exhausted t then
      refuse_update t "Working.update: too many lots, ids or turns";
    if bids then manage t b buy;
    if asks then manage t a sell
  end;
  reset b;
  reset a

let[@zero_alloc] closed t id =
  let i = known t id "Working.closed: unknown id" in
  if i <> 0 then retire t (on t (side id)) i

(* Whether a change already sent, from [j] on, could give it more. *)
let rec revivable t o j =
  j <> 0 && j <> o.outgoing
  && (let m = t.messages.(j) in m.total > o.traded || revivable t o m.after)

let refresh t b i price rank =
  let o = t.orders.(i) in
  if o.left = 0 && not (revivable t o o.first) then retire t b i
  else begin
    let lots = if o.first = 0 then o.left else Int.max 0 (t.messages.(o.last).total - o.traded) in
    expose b o (Int.max o.left (o.largest - o.traded));
    let l = if lots = 0 || (o.lots > 0 && o.level.tick = price) then o.level else ensure b price in
    if l != o.level || lots > o.lots then b.same <- false else if lots < o.lots then b.short <- true;
    set t b i l rank lots ~prune:true
  end

let[@zero_alloc] found t id ~price ~left =
  if left < 0 || not (valid price) then invalid_arg "Working.found: invalid price or lots";
  let i = known t id "Working.found: unknown id" in
  if i <> 0 then begin
    let o = t.orders.(i) and b = on t (side id) in
    check b o left "Working.found: too many lots";
    if left > 0 && price <> o.price && t.turn = max_int then invalid_arg "Working.found: no more turns";
    if left = 0 then retire t b i
    else begin
      if price <> o.price then begin
        t.turn <- t.turn + 1;
        o.turn <- t.turn;
        o.price <- price
      end;
      o.left <- left;
      clear t o;
      refresh t b i price o.turn
    end
  end

let reported t id ~answer unknown empty =
  let i = known t id unknown in
  if i <> 0 then begin
    let o = t.orders.(i) in
    if (answer || o.left = 0) && o.first = o.outgoing then invalid_arg empty
  end;
  i

(* A reduction keeps the place the order actually has. In particular
   it cannot put back a move the exchange just turned down. *)
let answered t b i =
  let o = t.orders.(i) in
  pop t o;
  let j = ref o.first and price = ref o.price and turn = ref o.turn in
  o.largest <- 0;
  while !j <> 0 do
    let m = t.messages.(!j) in
    o.largest <- Int.max o.largest m.total;
    if m.action = Move then begin price := m.price; turn := m.turn end;
    j := m.after
  done;
  refresh t b i !price !turn

let[@zero_alloc] accepted t id ~price ~left =
  if left < 0 || not (valid price) then invalid_arg "Working.accepted: invalid price or lots";
  let i = reported t id ~answer:true "Working.accepted: unknown id" "Working.accepted: no answer due" in
  if i <> 0 then begin
    let o = t.orders.(i) and b = on t (side id) in
    check b o left "Working.accepted: too many lots";
    let m = t.messages.(o.first) in
    if left = 0 && m.action = Cancel then retire t b i
    else begin
      (* After a refusal even a [Reduce] can add lots, and lose its place. *)
      if m.action = Move || price <> o.price || left > o.left then o.turn <- m.turn;
      o.price <- price;
      o.left <- left;
      answered t b i
    end
  end

let[@zero_alloc] rejected t id =
  let i = reported t id ~answer:true "Working.rejected: unknown id" "Working.rejected: no answer due" in
  if i <> 0 then begin
    let o = t.orders.(i) and b = on t (side id) in
    if t.messages.(o.first).action = New then retire t b i else answered t b i
  end

(* Drops reduce only what is at the exchange. Messages count trades,
   so unlike a fill a drop needn't reduce what a later move can leave. *)
let remove t i lots ~trade =
  let o = t.orders.(i) in
  if o.left = 0 && t.messages.(o.first).action = New then begin
    o.left <- t.messages.(o.first).total;
    pop t o
  end;
  o.left <- Int.max 0 (o.left - lots);
  if trade then o.traded <- o.traded + lots;
  refresh t (on t (side o.id)) i o.level.tick o.rank

let[@zero_alloc] dropped t id ~lots =
  if lots <= 0 then invalid_arg "Working.dropped: non-positive lots";
  let i = reported t id ~answer:false "Working.dropped: unknown id" "Working.dropped: order not sent" in
  if i <> 0 then remove t i lots ~trade:false

let count_trade t side price lots error =
  let volume = match side with Buy -> t.bought | Sell -> t.sold in
  if lots > max_int - volume then invalid_arg error;
  let amount = float_of_int price *. float_of_int lots in
  let cash = Float_u.to_float t.cash +. (match side with Buy -> -.amount | Sell -> amount) in
  let[@inline] exact x = Float.(abs x < 9007199254740992.) in
  t.cash <- Float_u.of_float (if exact amount && exact cash then cash else nan);
  match side with Buy -> t.bought <- volume + lots | Sell -> t.sold <- volume + lots

let[@zero_alloc] filled t id ~price ~lots =
  if lots <= 0 then invalid_arg "Working.filled: non-positive lots";
  let i = reported t id ~answer:false "Working.filled: unknown id" "Working.filled: order not sent" in
  count_trade t (side id) price lots "Working.filled: too many lots";
  if i <> 0 then remove t i lots ~trade:true

let[@zero_alloc] adjust t side ~price ~lots =
  if lots <= 0 then invalid_arg "Working.adjust: non-positive lots";
  count_trade t side price lots "Working.adjust: too many lots"
