open Pure

let no_bid = min_int
let no_ask = max_int

(* Money overflows [int] after 2^31 ticks in JavaScript. A wrong sign there
   would look like a profit. *)
let too_much () = invalid_arg "Blind: more money than an int holds"

let[@inline] add a b =
  let sum = a + b in
  if (a lxor sum) land (b lxor sum) < 0 then too_much () else sum

let[@inline] multiply a b =
  let product = a * b in
  if a <> 0 && (product / a <> b || (a = -1 && b = min_int)) then too_much () else product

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

(* One side's order, as the exchange has it and as the strategy knows it.

   Messages on their way are a queue of (sending event, price), oldest first,
   from [head] to [tail] in a ring. A cancel's price is [none]. While [resting] is
   [none] the oldest message, if any, is a new order; otherwise it replaces or
   cancels the one resting. So when that order goes, every message up to and
   including the next cancel goes with it. *)
type working = {
  side : Hindsight.side;
  none : int;
  mutable resting : int;
  mutable fills : int;  (* the event that will fill it, or Hindsight.never *)
  mutable wanted : int;
  mutable sent_at : int array;
  mutable prices : int array;
  mutable head : int;
  mutable tail : int;
  mutable live : int;  (* chains, each one order that could still trade *)
}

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
  let[@zero_alloc] buying (p @ local) = p.buy.live
  let[@zero_alloc] selling (p @ local) = p.sell.live
end

type ('e : immutable_data) strategy =
  | Strategy : ('e : immutable_data) 's.
      { start : (unit -> 's) @@ stateless portable;
        step : ('s -> 'e Past.t @ local -> #(int * int)) @@ stateless portable }
      -> 'e strategy

let strategy ~start step = Strategy { start; step }

module Result = struct
  type t = { bought : int; sold : int; taken : int; refused : int; sent : int; cash : int; mark : int }

  let position r = r.bought - r.sold
  let worth r = add r.cash (multiply (position r) r.mark)
end

module Log = struct
  type t = { mutable events : int array; mutable trades : int array; mutable n : int }
  (* trades.(2i) is the price. trades.(2i + 1) is 1 if a sale, plus 2 if
     taken. *)

  let create () = { events = [||]; trades = [||]; n = 0 }
  let[@zero_alloc] length t = t.n

  let[@zero_alloc] add t event (side : Hindsight.side) price ~taken =
    if t.n = Array.length t.events then begin
      let size = Int.max 16 (2 * t.n) in
      t.events <- Colstore.Grow.ints_keep t.events size ~fill:0;
      t.trades <- Colstore.Grow.ints_keep t.trades (2 * size) ~fill:0
    end;
    t.events.(t.n) <- event;
    t.trades.(2 * t.n) <- price;
    t.trades.((2 * t.n) + 1) <- (match side with Buy -> 0 | Sell -> 1) lor if taken then 2 else 0;
    t.n <- t.n + 1

  let[@inline] check t i = if i < 0 || i >= t.n then invalid_arg "Blind.Log"
  let[@zero_alloc] event t i = check t i; t.events.(i)
  let[@zero_alloc] price t i = check t i; t.trades.(2 * i)

  let[@zero_alloc] side t i : Hindsight.side =
    check t i;
    if t.trades.((2 * i) + 1) land 1 = 0 then Buy else Sell

  let[@zero_alloc] taken t i = check t i; t.trades.((2 * i) + 1) >= 2
end

let working side none =
  { side; none; resting = none; fills = Hindsight.never; wanted = none;
    sent_at = Array.make 8 0; prices = Array.make 8 0; head = 0; tail = 0; live = 0 }

let[@inline] slot w i = i land (Array.length w.sent_at - 1)

let[@zero_alloc] send w ~event price =
  let size = Array.length w.sent_at in
  if w.tail - w.head = size then begin
    let sent_at = Colstore.Grow.ints (2 * size) and prices = Colstore.Grow.ints (2 * size) in
    for i = w.head to w.tail - 1 do
      sent_at.(i land ((2 * size) - 1)) <- w.sent_at.(slot w i);
      prices.(i land ((2 * size) - 1)) <- w.prices.(slot w i)
    done;
    w.sent_at <- sent_at;
    w.prices <- prices
  end;
  w.sent_at.(slot w w.tail) <- event;
  w.prices.(slot w w.tail) <- price;
  w.tail <- w.tail + 1;
  if w.wanted = w.none then w.live <- w.live + 1;
  w.wanted <- price

(* The order at the head of the chain has traded or been refused. *)
let[@zero_alloc] gone w =
  w.resting <- w.none;
  w.fills <- Hindsight.never;
  w.live <- w.live - 1;
  let cancelled = ref false in
  while w.head < w.tail && not !cancelled do
    cancelled := w.prices.(slot w w.head) = w.none;
    w.head <- w.head + 1
  done;
  if w.head = w.tail then w.wanted <- w.none

type tally = {
  mutable bought : int;
  mutable sold : int;
  mutable taken : int;
  mutable refused : int;
  mutable sent : int;
  mutable last : int;  (* price traded *)
}

let[@zero_alloc] trade tally log (p : _ Past.t) w event price ~taken =
  (match w.side with
   | Buy ->
       tally.bought <- tally.bought + 1;
       p.position <- p.position + 1;
       p.cash <- add p.cash (-price)
   | Sell ->
       tally.sold <- tally.sold + 1;
       p.position <- p.position - 1;
       p.cash <- add p.cash price);
  if taken then tally.taken <- tally.taken + 1;
  tally.last <- price;
  (match log with None -> () | Some log -> Log.add log event w.side price ~taken);
  gone w

let[@inline] opposite : Hindsight.side -> Hindsight.side = function Buy -> Sell | Sell -> Buy

(* The event that sent the side's oldest message still on its way. *)
let[@inline] oldest w = if w.head = w.tail then max_int else w.sent_at.(slot w w.head)

(* It arrives just after event [i]. *)
let[@zero_alloc] deliver tally log (p : _ Past.t) w i ~post_only =
  let price = w.prices.(slot w w.head) and h = p.day.hindsight in
  w.head <- w.head + 1;
  w.resting <- price;
  if price = w.none then (w.live <- w.live - 1; w.fills <- Hindsight.never)
  else w.fills <- Hindsight.fill h ~at:i ~side:w.side ~price;
  if w.fills = Hindsight.marketable then
    if post_only then (tally.refused <- tally.refused + 1; gone w)
    else trade tally log p w i (Hindsight.best h ~at:i ~side:(opposite w.side)) ~taken:true

let run ?log (day : _ Day.t) ~delay ~post_only (Strategy s) =
  if delay < 0 then invalid_arg "Blind.run: negative delay";
  (match log with None -> () | Some (log : Log.t) -> log.n <- 0);
  let { Day.first; stop; times; hindsight; _ } = day in
  let buy = working Buy no_bid and sell = working Sell no_ask in
  let p = { Past.day; at = first; position = 0; cash = 0; buy; sell } in
  let tally = { bought = 0; sold = 0; taken = 0; refused = 0; sent = 0; last = 0 } in
  let state = s.start () in
  (* What arrives after event [i] and before the next, in the order sent, the
     bid first from one event. Nothing arrives after the last event's time. *)
  let rec arrive i =
    let event = Int.min (oldest buy) (oldest sell) in
    if event <> max_int && times.(event) <= max_int - delay then begin
      let time = times.(event) + delay in
      if (if i + 1 = stop then time <= times.(i) else time < times.(i + 1)) then begin
        if oldest buy = event then deliver tally log p buy i ~post_only;
        if oldest sell = event then deliver tally log p sell i ~post_only;
        arrive i
      end
    end
  in
  for i = first to stop - 1 do
    if buy.fills = i then trade tally log p buy i buy.resting ~taken:false;
    if sell.fills = i then trade tally log p sell i sell.resting ~taken:false;
    p.at <- i;
    let #(bid, ask) = s.step state p in
    if bid >= ask then invalid_arg "Blind.run: bid at or above ask";
    if bid <> buy.wanted then (tally.sent <- tally.sent + 1; send buy ~event:i bid);
    if ask <> sell.wanted then (tally.sent <- tally.sent + 1; send sell ~event:i ask);
    arrive i
  done;
  let mark =
    if p.position = 0 || stop = first then 0
    else begin
      let side : Hindsight.side = if p.position > 0 then Buy else Sell in
      let best = Hindsight.best hindsight ~at:(stop - 1) ~side in
      if best = min_int || best = max_int then tally.last else best
    end
  in
  { Result.bought = tally.bought; sold = tally.sold; taken = tally.taken; refused = tally.refused;
    sent = tally.sent; cash = p.cash; mark }

let test ?log (Sealed.Sealed day @ once) ~delay ~post_only strategy = run ?log day ~delay ~post_only strategy
