(* refs.(0 .. shown - 1) are the reference numbers that were the highest yet
   when shown, so strictly increasing, and at.(i) is the event that showed
   refs.(i). A number below the highest was entered before the first of these
   above it.

   [matching] says displayed orders were trading on contact after the last
   event: not halted, and not still crossed as a reopening is printed.
   Otherwise Hindsight hears no rests and an empty touch, and when matching
   resumes it hears both best prices, as they may meet what waited. *)

open Md

type t = {
  book : Orders.t;
  hindsight : Hindsight.t option;
  tick : int;
  mutable events : int;
  mutable trading : bool;
  mutable matching : bool;
  mutable refs : int array;
  mutable at : int array;
  mutable shown : int;
}

let create ?(tick = 1) ?hindsight () =
  if tick < 1 then invalid_arg "Itch.Stock.create: tick below 1";
  { book = Orders.create (); hindsight; tick; events = 0; trading = true; matching = true; refs = [||]; at = [||]; shown = 0 }

let[@zero_alloc] events t = t.events
let[@zero_alloc] book t = t.book
let[@zero_alloc] trading t = t.trading

let[@zero_alloc] above t id =
  let lo = ref 0 and hi = ref t.shown in
  while !lo < !hi do
    let i = (!lo + !hi) / 2 in
    if t.refs.(i) <= id then lo := i + 1 else hi := i
  done;
  !lo

let[@inline] is_newest t id = t.shown = 0 || id > t.refs.(t.shown - 1)

(* The event giving a new order its place in the queue. *)
let[@zero_alloc] priority t id = if is_newest t id then t.events else t.at.(above t id)

let[@zero_alloc] show t id =
  if is_newest t id then begin
    if t.shown = Array.length t.refs then begin
      let size = Int.max 16 (2 * t.shown) in
      let refs = Colstore.Grow.ints_keep t.refs size ~fill:0 and at = Colstore.Grow.ints_keep t.at size ~fill:0 in
      t.refs <- refs;
      t.at <- at
    end;
    t.refs.(t.shown) <- id;
    t.at.(t.shown) <- t.events;
    t.shown <- t.shown + 1
  end

let[@zero_alloc] add t m =
  let id = Decoder.order_id m in
  let side =
    match Decoder.side m with
    | 'B' -> Depth.Bid
    | 'S' -> Ask
    | _ -> invalid_arg "Itch.Stock: bad side"
  in
  Orders.add t.book ~id ~side ~price:(Decoder.price m) ~qty:(Decoder.qty m) ~born:(priority t id);
  show t id

let[@zero_alloc] replace t m =
  let id = Decoder.new_id m in
  Orders.replace t.book ~id:(Decoder.order_id m) ~new_id:id ~price:(Decoder.price m) ~qty:(Decoder.qty m)
    ~born:(priority t id);
  show t id

let[@inline] side = function Depth.Bid -> Hindsight.Buy | Ask -> Sell

(* The tick a price between two counts as: the one further from the other
   side. Only an order at that tick beats it exactly when it should. *)
let[@inline] on_grid t side price =
  match side with
  | Hindsight.Buy -> if price = min_int then price else price / t.tick
  | Sell -> if price = max_int then price else (price / t.tick) + if price mod t.tick = 0 then 0 else 1

(* The other side came to a resting order at [price], or past it. Queued
   orders at that tick are released if born before [born]; at 0, none. *)
let[@inline] traded t h side ~price ~born =
  Hindsight.executed h ~side ~price:(on_grid t side price) ~born:(if price mod t.tick = 0 then born else 0)

(* [id] is the order this event showed, if [adds]. *)
let[@zero_alloc] close t h ~adds id =
  let d = Orders.depth t.book in
  let bid = Depth.best_bid d and ask = Depth.best_ask d and was = t.matching in
  t.matching <- t.trading && bid < ask;
  let bid = on_grid t Buy bid and ask = on_grid t Sell ask in
  if not t.matching then Hindsight.touch h ~bid:min_int ~ask:max_int
  else begin
    if not was then begin
      if bid <> min_int then Hindsight.rested h ~side:Buy ~price:bid;
      if ask <> max_int then Hindsight.rested h ~side:Sell ~price:ask
    end
    else if adds then begin
      let side = side (Orders.side t.book id) in
      Hindsight.rested h ~side ~price:(on_grid t side (Orders.price t.book id))
    end;
    Hindsight.touch h ~bid ~ask
  end

let[@zero_alloc] trade t m =
  let id = Decoder.order_id m in
  let maker = side (Orders.side t.book id) and shown = Orders.price t.book id and born = Orders.born t.book id in
  let price = match Decoder.kind m with 'C' -> Decoder.price m | _ -> shown in
  Orders.execute t.book ~id ~qty:(Decoder.qty m);
  match t.hindsight with
  | None -> ()
  | Some h ->
      ignore (Hindsight.begin_event h : int);
      traded t h maker ~price ~born:(if price = shown then born else 0);
      close t h ~adds:false id

let[@zero_alloc] record t m =
  match t.hindsight with
  | None -> ()
  | Some h -> (
      ignore (Hindsight.begin_event h : int);
      match Decoder.kind m with
      | 'A' | 'F' -> close t h ~adds:true (Decoder.order_id m)
      | 'U' -> close t h ~adds:true (Decoder.new_id m)
      | 'Q' ->
          if Decoder.qty m > 0 then begin
            traded t h Buy ~price:(Decoder.price m) ~born:0;
            traded t h Sell ~price:(Decoder.price m) ~born:0
          end;
          close t h ~adds:false 0
      | _ -> close t h ~adds:false 0)

let[@zero_alloc] apply t m =
  let event =
    match Decoder.kind m with
    | 'E' | 'C' -> trade t m; true
    | 'A' | 'F' -> add t m; record t m; true
    | 'U' -> replace t m; record t m; true
    | 'X' -> Orders.reduce t.book ~id:(Decoder.order_id m) ~qty:(Decoder.qty m); record t m; true
    | 'D' -> Orders.remove t.book ~id:(Decoder.order_id m); record t m; true
    | 'Q' -> record t m; true
    | 'H' -> t.trading <- Decoder.trading_state m = 'T'; record t m; true
    | _ -> false
  in
  if event then t.events <- t.events + 1;
  event
