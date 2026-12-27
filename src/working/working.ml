open Pure

module Grow = Colstore.Grow

let init n f =
  let a = Array.make n (f 0) in
  for i = 1 to n - 1 do a.(i) <- f i done;
  a

type side = Buy | Sell
type action = New | Reduce | Move | Cancel
type message = #{ id : int; action : action; side : side; price : int; total : int }

let no_limit = -1
let valid price = price <> min_int && price <> max_int
let[@zero_alloc] side id = if id land 1 = 0 then Buy else Sell
let better side a b = match side with Buy -> a > b | Sell -> a < b

(* A compressed binary tree on the bits of a price or sequence number. Only
   bits distinguishing two keys have branches, most significant first.
   A leaf holds a slot or a size. A branch holds the largest size below it,
   so finding the first price with room for an order takes at most one
   word's worth of steps, even with many small gaps at better prices. *)
module Index = struct
  type node = {
    mutable key : int;
    mutable bit : int;
    mutable low : int;
    mutable high : int;
    mutable parent : int;
    mutable value : int;
  }

  type t = { mutable nodes : node array; mutable root : int; mutable free : int }

  let node low = { key = 0; bit = -1; low; high = 0; parent = 0; value = 0 }
  let create () = { nodes = [|node 0; node 0|]; root = 0; free = 1 }

  let[@zero_alloc assume] [@inline never] grow t =
    let a = t.nodes in
    let n = Array.length a in
    t.nodes <- init (2 * n) (fun i ->
        if i < n then a.(i) else node ((i + 1) land (2 * n - 1)));
    t.free <- n

  let alloc t =
    if t.free = 0 then grow t;
    let i = t.free in
    t.free <- t.nodes.(i).low;
    i

  let release t i =
    t.nodes.(i).low <- t.free;
    t.free <- i

  let rec propagate a i =
    if i <> 0 then begin
      let p = a.(i) in
      let v = Int.max a.(p.low).value a.(p.high).value in
      if p.value <> v then begin
        p.value <- v;
        propagate a p.parent
      end
    end

  let set t i value =
    let p = t.nodes.(i) in
    if p.value <> value then begin
      p.value <- value;
      propagate t.nodes p.parent
    end

  let replace t parent old child =
    t.nodes.(child).parent <- parent;
    if parent = 0 then t.root <- child
    else begin
      let p = t.nodes.(parent) in
      if p.low = old then p.low <- child else p.high <- child;
      propagate t.nodes parent
    end

  let remove t i =
    let a = t.nodes and parent = t.nodes.(i).parent in
    if parent = 0 then t.root <- 0
    else begin
      let p = a.(parent) in
      replace t p.parent parent (if p.low = i then p.high else p.low);
      release t parent
    end;
    release t i

  let high key bit = (key lxor min_int) land (1 lsl bit) <> 0

  let rec descend a key i =
    let p = a.(i) in
    if p.bit < 0 then i else descend a key (if high key p.bit then p.high else p.low)

  let find t key =
    let i = descend t.nodes key t.root in
    if t.nodes.(i).key = key then i else 0

  let rec top x n = if x <= 1 then n else top (x lsr 1) (n + 1)

  let rec below a bit i =
    let parent = a.(i).parent in
    if parent = 0 || a.(parent).bit > bit then i else below a bit parent

  let insert t key =
    let old = descend t.nodes key t.root in
    if old <> 0 && t.nodes.(old).key = key then old
    else begin
      let i = alloc t in
      let p = t.nodes.(i) in
      p.key <- key;
      p.bit <- -1;
      p.value <- 0;
      if old = 0 then replace t 0 0 i
      else begin
        let diff = key lxor t.nodes.(old).key in
        let bit = if diff < 0 then Sys.int_size - 1 else top diff 0 in
        let other = below t.nodes bit old in
        let j = alloc t in
        let b = t.nodes.(j) and q = t.nodes.(other) in
        b.bit <- bit;
        b.low <- if high key bit then other else i;
        b.high <- if high key bit then i else other;
        b.value <- q.value;
        replace t q.parent other j;
        q.parent <- j;
        p.parent <- j
      end;
      i
    end

  let rec first a i lots =
    let p = a.(i) in
    if p.bit < 0 then i
    else first a (if a.(p.low).value >= lots then p.low else p.high) lots

  let needing t lots =
    if t.nodes.(t.root).value < lots then 0 else first t.nodes t.root lots

  let rec list a i dst n =
    let p = a.(i) in
    if i = 0 then n
    else if p.bit < 0 then begin dst.(n) <- i; n + 1 end
    else list a p.high dst (list a p.low dst n)
end

(* Slot zero links the ends of the live list. At a price [older] and
   [younger] link orders by the time they were sent there, not by id.
   The exchange's price and turn survive until a move is confirmed. *)
type order = {
  mutable id : int;
  mutable next : int;
  mutable prev : int;
  mutable older : int;
  mutable younger : int;
  mutable price : int;
  mutable turn : int;
  mutable left : int;
  mutable traded : int;
  mutable tick : int;
  mutable rank : int;
  mutable lots : int;
  mutable possible : int;
  mutable first : int;
  mutable last : int;
  mutable waiting : int;
  mutable outgoing : int;
  mutable queued : int;
  mutable largest : int;
  mutable dest : int;
  mutable keep : int;
}

let order next =
  { id = 0; next; prev = 0; older = 0; younger = 0; price = 0; turn = 0; left = 0; traded = 0;
    tick = 0; rank = 0; lots = 0; possible = 0; first = 0; last = 0; waiting = 0; outgoing = 0; queued = 0;
    largest = 0; dest = 0; keep = 0 }

(* Only the first untaken message of each order needs a place in the
   send queue. Key it by send time. Then finishing an order can return
   its whole chain to the pool at once, however the messages interleave. *)
type pending = {
  mutable action : action;
  mutable price : int;
  mutable total : int;
  mutable turn : int;
  mutable after : int;
}

let pending after = { action = New; price = 0; total = 0; turn = 0; after }

type level = {
  mutable price : int;
  mutable oldest : int;
  mutable youngest : int;
  mutable lots : int;
  mutable target : int;
  mutable extra : int;
}

let level () = { price = 0; oldest = 0; youngest = 0; lots = 0; target = 0; extra = 0 }

type book = {
  side : side;
  none : int;
  prices : Index.t;
  mutable levels : level array;
  mutable sorted : int array;
  mutable length : int;
  mutable size : int;
  mutable exposure : int;
  mutable requested : int;
  mutable best_request : int;
}

let book side none =
  { side; none; prices = Index.create (); levels = [|level (); level ()|]; sorted = Grow.ints 2;
    length = 0; size = 0; exposure = 0; requested = 0; best_request = none }

type t = {
  bids : book;
  asks : book;
  ids : Index.t;
  sending : Index.t;
  sides : int array;
  mutable issued : int;
  mutable turn : int;
  mutable orders : order array;
  mutable free : int;
  mutable count : int;
  mutable messages : pending array;
  mutable spare : int;
  mutable unsent : int;
  mutable bought : int;
  mutable sold : int;
  mutable cash : int;
}

let create () =
  { bids = book Buy min_int; asks = book Sell max_int; ids = Index.create ();
    sending = Index.create (); sides = Grow.ints 256;
    issued = 0; turn = 0; orders = [|order 0; order 0|]; free = 1; count = 0;
    messages = [|pending 0; pending 0|]; spare = 1; unsent = 0; bought = 0; sold = 0; cash = 0 }

let[@zero_alloc assume] [@inline never] grow_orders t =
  let a = t.orders in
  let n = Array.length a in
  t.orders <- init (2 * n) (fun i ->
      if i < n then a.(i) else order ((i + 1) land (2 * n - 1)));
  t.free <- n

let[@zero_alloc assume] [@inline never] grow_messages t =
  let a = t.messages in
  let n = Array.length a in
  t.messages <- init (2 * n) (fun i ->
      if i < n then a.(i) else pending ((i + 1) land (2 * n - 1)));
  t.spare <- n

let[@zero_alloc assume] [@inline never] grow_levels b =
  let a = b.levels and n = Array.length b.prices.nodes in
  b.levels <- init n (fun i -> if i < Array.length a then a.(i) else level ());
  b.sorted <- Grow.ints n

let[@zero_alloc] position t = t.bought - t.sold
let[@zero_alloc] bought t = t.bought
let[@zero_alloc] sold t = t.sold
let[@zero_alloc] cash t = t.cash
let[@zero_alloc] could_buy t = t.bids.exposure
let[@zero_alloc] could_sell t = t.asks.exposure
let[@zero_alloc] count t = t.count
let[@zero_alloc] unsent t = t.unsent
let on t = function Buy -> t.bids | Sell -> t.asks
let[@zero_alloc] wanted t side = (on t side).size

let key b price = if b.side = Buy then lnot price else price
let locate b price = Index.find b.prices (key b price)

let[@zero_alloc] wanted_at t side ~price =
  let b = on t side in
  b.levels.(locate b price).lots

let[@zero_alloc] best t side =
  let b = on t side in
  let j = Index.needing b.prices 1 in
  if j = 0 then b.none else b.levels.(j).price

let ensure b price =
  let j = Index.insert b.prices (key b price) in
  if j >= Array.length b.levels then grow_levels b;
  b.levels.(j).price <- price;
  j

let lookup t n = t.ids.nodes.(Index.find t.ids n).value

let[@zero_alloc] live t id =
  let i = lookup t (id asr 1) in
  i <> 0 && t.orders.(i).id = id

let require t id error =
  let i = lookup t (id asr 1) in
  if i = 0 || t.orders.(i).id <> id then invalid_arg error;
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

(* Every number from 1 through [issued] has been used. Keep the side bit
   for recent numbers too. Remembering every finished order's side would
   take space proportional to the day's turnover. *)
let remember t n side =
  let i = (n lsr 4) land 255 and bit = 1 lsl (n land 15) in
  let v = t.sides.(i) in
  t.sides.(i) <- if side = Buy then v land lnot bit else v lor bit

let known t id error =
  let n = id asr 1 in
  if n <= 0 || n > t.issued then invalid_arg error;
  let i = lookup t n in
  if i <> 0 then begin
    if t.orders.(i).id <> id then invalid_arg error
  end else if t.issued - n < 4096 then begin
    let bit = (t.sides.((n lsr 4) land 255) lsr (n land 15)) land 1 in
    if bit <> id land 1 then invalid_arg error
  end;
  i

let enqueue t i j =
  t.orders.(i).outgoing <- j;
  Index.set t.sending (Index.insert t.sending t.messages.(j).turn) i

let send t i action price total =
  if t.spare = 0 then grow_messages t;
  let j = t.spare and a = t.messages and o = t.orders.(i) in
  let m = a.(j) in
  t.spare <- m.after;
  m.action <- action;
  m.price <- price;
  m.total <- total;
  m.turn <- t.turn;
  m.after <- 0;
  if o.first = 0 then o.first <- j else a.(o.last).after <- j;
  o.last <- j;
  o.waiting <- o.waiting + 1;
  (* A fill or drop can answer New on its own. Keep the maximum of
     everything after it so that answer needn't walk the queue. *)
  if action <> New then o.largest <- Int.max o.largest total;
  if o.outgoing = 0 then enqueue t i j;
  o.queued <- o.queued + 1;
  t.unsent <- t.unsent + 1

let[@zero_alloc] take t =
  let k = Index.needing t.sending 1 in
  if k = 0 then invalid_arg "Working.take: nothing to send";
  let i = t.sending.nodes.(k).value in
  let o = t.orders.(i) in
  let m = t.messages.(o.outgoing) in
  Index.remove t.sending k;
  if m.after = 0 then o.outgoing <- 0 else enqueue t i m.after;
  o.queued <- o.queued - 1;
  t.unsent <- t.unsent - 1;
  #{ id = o.id; action = m.action; side = side o.id; price = m.price; total = m.total }

let pop t o =
  let j = o.first in
  let m = t.messages.(j) in
  o.first <- m.after;
  o.waiting <- o.waiting - 1;
  m.after <- t.spare;
  t.spare <- j

let clear t (o : order) =
  if o.outgoing <> 0 then begin
    Index.remove t.sending (Index.find t.sending t.messages.(o.outgoing).turn);
    t.unsent <- t.unsent - o.queued;
    o.queued <- 0;
    o.outgoing <- 0
  end;
  if o.first <> 0 then begin
    t.messages.(o.last).after <- t.spare;
    t.spare <- o.first;
    o.first <- 0;
    o.waiting <- 0
  end;
  o.largest <- 0

let expose b o lots =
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

(* During update the index holds gaps, and even an empty level must
   stay in the price list until both passes over it have finished. *)
let resize b j by =
  let l = b.levels.(j) in
  l.lots <- l.lots + by;
  if b.length = 0 then begin
    if l.lots = 0 && l.target = 0 then Index.remove b.prices j
    else Index.set b.prices j l.lots
  end

let project t b i price rank lots =
  let o = t.orders.(i) in
  let same = price = o.tick && rank = o.rank in
  if same && o.lots > 0 && lots > 0 then begin
    if lots <> o.lots then resize b (locate b price) (lots - o.lots)
  end else begin
    if o.lots > 0 then begin
      let j = locate b o.tick in
      leave t b.levels.(j) o;
      resize b j (-o.lots)
    end;
    if lots > 0 then begin
      let j = ensure b price in
      join t b.levels.(j) i rank;
      resize b j lots
    end
  end;
  b.size <- b.size - o.lots + lots;
  o.tick <- price;
  o.rank <- rank;
  o.lots <- lots

let retire t b i =
  let a = t.orders and o = t.orders.(i) in
  project t b i o.tick o.rank 0;
  expose b o 0;
  clear t o;
  Index.remove t.ids (Index.find t.ids (o.id asr 1));
  a.(o.prev).next <- o.next;
  a.(o.next).prev <- o.prev;
  o.next <- t.free;
  t.free <- i;
  t.count <- t.count - 1

let next_turn t =
  t.turn <- t.turn + 1;
  t.turn

let top_up t b price lots =
  if t.free = 0 then grow_orders t;
  let a = t.orders and i = t.free in
  let o = a.(i) in
  t.free <- o.next;
  o.next <- 0;
  o.prev <- a.(0).prev;
  a.(o.prev).next <- i;
  a.(0).prev <- i;
  t.count <- t.count + 1;
  t.issued <- t.issued + 1;
  remember t t.issued b.side;
  o.id <- (t.issued lsl 1) lor (if b.side = Buy then 0 else 1);
  Index.set t.ids (Index.insert t.ids t.issued) i;
  o.price <- price;
  o.turn <- next_turn t;
  o.left <- 0;
  o.traded <- 0;
  expose b o lots;
  project t b i price o.turn lots;
  send t i New price lots;
  o.id

let[@zero_alloc] place t side ~price ~lots =
  if lots <= 0 || not (valid price) then invalid_arg "Working.place: invalid price or lots";
  let b = on t side in
  if lots > max_int - b.exposure then invalid_arg "Working.place: too many lots";
  if t.issued = max_int lsr 1 || t.turn = max_int then invalid_arg "Working.place: no more ids or turns";
  top_up t b price lots

let amend t b i price lots =
  let o = t.orders.(i) in
  let action = if lots = 0 then Cancel else if price = o.tick && lots < o.lots then Reduce else Move in
  let sent = next_turn t in
  let turn = if action = Move then sent else o.rank in
  let price = if action = Cancel then o.tick else price in
  expose b o (Int.max lots o.possible);
  project t b i price turn lots;
  send t i action price (o.traded + lots)

let[@zero_alloc] change t id ~price ~lots =
  if lots < 0 || not (valid price) then invalid_arg "Working.change: invalid price or lots";
  let i = known t id "Working.change: unknown id" in
  if i <> 0 then begin
    let o = t.orders.(i) and b = on t (side id) in
    if lots <> o.lots || (lots > 0 && price <> o.tick) then begin
      check b o lots "Working.change: too many lots";
      if t.turn = max_int then
        invalid_arg "Working.change: no more turns";
      amend t b i price lots
    end
  end

let[@zero_alloc] want t side ~price ~lots =
  if valid price && lots > 0 then begin
    let b = on t side in
    if lots > max_int - b.requested then invalid_arg "Working.want: too many lots";
    let j = ensure b price in
    let l = b.levels.(j) in
    l.target <- l.target + lots;
    b.requested <- b.requested + lots;
    if better side price b.best_request then b.best_request <- price
  end

let prepare b =
  b.length <- Index.list b.prices.nodes b.prices.root b.sorted 0

let finish b =
  for k = 0 to b.length - 1 do
    let j = b.sorted.(k) in
    let l = b.levels.(j) in
    l.target <- 0;
    if l.lots = 0 then Index.remove b.prices j else Index.set b.prices j l.lots
  done;
  b.length <- 0;
  b.best_request <- b.none;
  b.requested <- 0

let[@zero_alloc] discard t =
  prepare t.bids;
  prepare t.asks;
  finish t.bids;
  finish t.asks

let clamped a b =
  let sum = a + b in
  if (a lxor sum) land (b lxor sum) >= 0 then sum else if a < 0 then min_int else max_int

(* Trim only when already over the limit. Otherwise a move from a
   vanished price can still serve a worse price in full, as in Blind. *)
let gaps b held limit =
  let limited = limit <> no_limit in
  let over = limited && clamped held b.exposure > limit in
  let fits = Int.max 0 (clamped limit (-held)) in
  let left = ref (if over then fits else max_int) in
  for k = 0 to b.length - 1 do
    let j = b.sorted.(k) in
    let l = b.levels.(j) in
    l.target <- Int.min l.target !left;
    left := !left - l.target;
    Index.set b.prices j (Int.max 0 (l.target - l.lots))
  done;
  if not limited then max_int
  else if held < 0 then Int.max 0 (clamped limit (-(held + b.exposure)))
  else Int.max 0 (fits - b.exposure)

let changes t b =
  let turns = ref 0 in
  for k = 0 to b.length - 1 do
    let l = b.levels.(b.sorted.(k)) in
    if l.target = 0 then begin
      let i = ref l.oldest in
      while !i <> 0 do
        let o = t.orders.(!i) in
        let whole = Index.needing b.prices o.lots in
        let dest = if whole <> 0 then whole else Index.needing b.prices 1 in
        o.dest <- dest;
        if dest <> 0 then begin
          let gap = b.prices.nodes.(dest).value in
          o.keep <- Int.min gap o.lots;
          Index.set b.prices dest (gap - o.keep)
        end;
        incr turns;
        i := o.younger
      done
    end else if l.lots > l.target then begin
      let i = ref l.youngest and excess = ref (l.lots - l.target) in
      while !excess > 0 do
        let o = t.orders.(!i) in
        excess := !excess - o.lots;
        incr turns;
        i := o.older
      done
    end
  done;
  !turns

(* Work out both sides before queuing anything. Even a reduction doesn't
   free room until its answer arrives. *)
let plan t b held limit =
  let room = gaps b held limit in
  let turns = changes t b in
  let extra = ref 0 and orders = ref 0 in
  for k = 0 to b.length - 1 do
    let j = b.sorted.(k) in
    let l = b.levels.(j) in
    l.extra <- Int.min (room - !extra) b.prices.nodes.(j).value;
    extra := !extra + l.extra;
    if l.extra > 0 then incr orders
  done;
  #(!extra <= max_int - b.exposure, !orders, turns + !orders)

let apply t b =
  for k = 0 to b.length - 1 do
    let l = b.levels.(b.sorted.(k)) in
    if l.target > 0 then
      while l.lots > l.target do
        let i = l.youngest in
        let keep = Int.max 0 (t.orders.(i).lots - (l.lots - l.target)) in
        amend t b i l.price keep
      done
  done;
  for k = 0 to b.length - 1 do
    let l = b.levels.(b.sorted.(k)) in
    if l.target = 0 then
      while l.oldest <> 0 do
        let i = l.oldest in
        let o = t.orders.(i) in
        if o.dest = 0 then amend t b i l.price 0
        else amend t b i b.levels.(o.dest).price o.keep
      done
  done;
  for k = 0 to b.length - 1 do
    let l = b.levels.(b.sorted.(k)) in
    if l.extra > 0 then ignore (top_up t b l.price l.extra : int)
  done

let[@zero_alloc] update t ~limit =
  let bids = t.bids and asks = t.asks in
  prepare bids;
  prepare asks;
  if limit < no_limit || bids.best_request >= asks.best_request then begin
    finish bids;
    finish asks;
    invalid_arg "Working.update: invalid limit or crossed prices"
  end;
  let held = position t in
  let #(buy, nb, tb) = plan t bids held limit in
  let #(sell, ns, ts) = plan t asks (-held) limit in
  if not (buy && sell) || nb + ns > (max_int lsr 1) - t.issued || tb > max_int - t.turn - ts then begin
    finish bids;
    finish asks;
    invalid_arg "Working.update: too many lots, ids or turns"
  end;
  apply t bids;
  apply t asks;
  finish bids;
  finish asks

let[@zero_alloc] closed t id =
  let i = known t id "Working.closed: unknown id" in
  if i <> 0 then retire t (on t (side id)) i

let[@zero_alloc] found t id ~price ~left =
  if left < 0 || not (valid price) then invalid_arg "Working.found: invalid price or lots";
  let i = known t id "Working.found: unknown id" in
  if i <> 0 then begin
    let o = t.orders.(i) and b = on t (side id) in
    if left = 0 then retire t b i
    else begin
      check b o left "Working.found: too many lots";
      if price <> o.price then begin
        if t.turn = max_int then invalid_arg "Working.found: no more turns";
        o.turn <- next_turn t;
        o.price <- price
      end;
      o.left <- left;
      clear t o;
      expose b o left;
      project t b i price o.turn left
    end
  end

let answering t id unknown empty =
  let i = known t id unknown in
  if i <> 0 then begin
    let o = t.orders.(i) in
    if o.first = o.outgoing then invalid_arg empty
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
  let lots = if o.first = 0 then o.left else Int.max 0 (t.messages.(o.last).total - o.traded) in
  expose b o (Int.max o.left (o.largest - o.traded));
  project t b i !price !turn lots

let[@zero_alloc] accepted t id ~price ~left =
  if left < 0 || not (valid price) then invalid_arg "Working.accepted: invalid price or lots";
  let i = answering t id "Working.accepted: unknown id" "Working.accepted: nothing awaiting an answer" in
  if i <> 0 then begin
    let o = t.orders.(i) and b = on t (side id) in
    if left = 0 then retire t b i
    else begin
      check b o left "Working.accepted: too many lots";
      let m = t.messages.(o.first) in
      if m.action = Move || price <> o.price then o.turn <- m.turn;
      o.price <- price;
      o.left <- left;
      answered t b i
    end
  end

let[@zero_alloc] rejected t id =
  let i = answering t id "Working.rejected: unknown id" "Working.rejected: nothing awaiting an answer" in
  if i <> 0 then begin
    let o = t.orders.(i) and b = on t (side id) in
    if t.messages.(o.first).action = New then retire t b i else answered t b i
  end

let reported t id unknown untaken =
  let i = known t id unknown in
  if i <> 0 then begin
    let o = t.orders.(i) in
    if o.left = 0 && o.first = o.outgoing then invalid_arg untaken
  end;
  i

(* Drops reduce only what is at the exchange. Messages count trades,
   so unlike a fill a drop needn't reduce what a later move can leave. *)
let remove t i lots ~trade =
  let o = t.orders.(i) in
  let b = on t (side o.id) in
  if o.left = 0 then begin
    o.left <- t.messages.(o.first).total;
    pop t o
  end;
  if lots >= o.left then retire t b i
  else begin
    o.left <- o.left - lots;
    if trade then o.traded <- o.traded + lots;
    let wanted = if o.first = 0 then o.left else Int.max 0 (t.messages.(o.last).total - o.traded) in
    expose b o (Int.max o.left (o.largest - o.traded));
    project t b i o.tick o.rank wanted
  end

let[@zero_alloc] dropped t id ~lots =
  if lots <= 0 then invalid_arg "Working.dropped: non-positive lots";
  let i = reported t id "Working.dropped: unknown id" "Working.dropped: order not sent" in
  if i <> 0 then remove t i lots ~trade:false

let[@zero_alloc] filled t id ~price ~lots =
  if lots <= 0 then invalid_arg "Working.filled: non-positive lots";
  let i = reported t id "Working.filled: unknown id" "Working.filled: order not sent" in
  let buy = side id = Buy in
  let volume = if buy then t.bought else t.sold in
  if lots > max_int - volume then invalid_arg "Working.filled: too many lots";
  if buy && price = min_int then invalid_arg "Working.filled: amount exceeds int range";
  let tick = if buy then -price else price in
  let amount = tick * lots in
  if lots > 1 && amount / lots <> tick then invalid_arg "Working.filled: amount exceeds int range";
  let cash = t.cash + amount in
  if (t.cash lxor cash) land (amount lxor cash) < 0 then invalid_arg "Working.filled: cash exceeds int range";
  t.cash <- cash;
  if buy then t.bought <- volume + lots else t.sold <- volume + lots;
  if i <> 0 then remove t i lots ~trade:true
