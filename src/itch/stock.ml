(* refs.(0 .. shown - 1) are the reference numbers that were the highest yet
   when shown, so strictly increasing, and at.(i) is the event that showed
   refs.(i). A number below the highest was entered before the first of these
   above it.

   [matching] says displayed orders were trading on contact after the last
   event: not halted, and not still being reopened. Otherwise Hindsight hears
   no rests and an empty touch. It still sees every change of size.

   A reopening comes in pieces: some of the auction's executions, its print,
   the trading action, then the other executions, by now with ordinary messages
   among them. Until the last of them the book still shows orders already sold.
   Those priced through the print should all have been, so [through] counts
   their shares, and matching resumes with the first ordinary message to find
   none. The next halt forgets the print.

   An order was in the auction if the book had it at the print. That is not
   quite [born <= print]: one can be entered before and shown after. Those that
   could be confused, at or through the clearing price, are listed in absent,
   which is searched only for orders that otherwise qualify.

   Whatever can refuse an event does so before the book changes: check_room,
   then place, then the book itself. *)

open Md

type t = {
  book : Orders.t;
  hindsight : Hindsight.t option;
  tick : int;
  mutable events : int;
  mutable released : bool;  (* by the last trading action, H *)
  mutable operating : bool;  (* no operational halt, h *)
  mutable matching : bool;
  mutable print : int;  (* the last reopening's event, -1 before any *)
  mutable clearing : int;  (* and its price *)
  mutable through : int;
  mutable absent : int array;
  mutable absences : int;
  mutable refs : int array;
  mutable at : int array;
  mutable shown : int;
}

let create ?(tick = 1) ?hindsight () =
  if tick < 1 then invalid_arg "Itch.Stock.create: tick below 1";
  (match hindsight with
   | Some h when Hindsight.length h > 0 -> invalid_arg "Itch.Stock.create: hindsight is not empty"
   | _ -> ());
  { book = Orders.create (); hindsight; tick; events = 0; released = false; operating = true; matching = false;
    print = -1; clearing = 0; through = 0; absent = [||]; absences = 0;
    refs = [||]; at = [||]; shown = 0 }

let[@zero_alloc] events t = t.events
let[@zero_alloc] book t = t.book
let[@zero_alloc] trading t = t.released && t.operating

let[@zero_alloc] above t id =
  let lo = ref 0 and hi = ref t.shown in
  while !lo < !hi do
    let i = (!lo + !hi) / 2 in
    if t.refs.(i) <= id then lo := i + 1 else hi := i
  done;
  !lo

let[@inline] is_newest t id = t.shown = 0 || id > t.refs.(t.shown - 1)

let[@zero_alloc] reserve t =
  if t.shown = Array.length t.refs then begin
    let size = Int.max 16 (2 * t.shown) in
    let refs = Colstore.Grow.ints_keep t.refs size ~fill:0 and at = Colstore.Grow.ints_keep t.at size ~fill:0 in
    t.refs <- refs;
    t.at <- at
  end

(* The event giving a new order its place in the queue. *)
let[@zero_alloc] place t id =
  if is_newest t id then (reserve t; t.events)
  else
    let i = above t id in
    if i > 0 && t.refs.(i - 1) = id then invalid_arg "Itch.Stock: reference number used before";
    if t.absences = Array.length t.absent then
      t.absent <- Colstore.Grow.ints_keep t.absent (Int.max 16 (2 * t.absences)) ~fill:0;
    t.at.(i)

let[@zero_alloc] show t id =
  if is_newest t id then begin
    t.refs.(t.shown) <- id;
    t.at.(t.shown) <- t.events;
    t.shown <- t.shown + 1
  end

let[@inline] is_through t side price = match side with Depth.Bid -> price > t.clearing | Ask -> price < t.clearing

let[@zero_alloc] is_absent t id =
  let i = ref 0 in
  while !i < t.absences && t.absent.(!i) <> id do incr i done;
  !i < t.absences

let[@inline] was_there t id born = born <= t.print && not (is_absent t id)

(* How much of [through] goes with [qty] of a live order. *)
let[@zero_alloc] settling t id qty =
  if t.through > 0 && is_through t (Orders.side t.book id) (Orders.price t.book id) && was_there t id (Orders.born t.book id)
  then qty
  else 0

let[@zero_alloc] settling_all t id = if t.through > 0 then settling t id (Orders.qty t.book id) else 0
let[@zero_alloc] settle t settled = t.through <- t.through - settled

(* [id] has just joined the book. *)
let[@zero_alloc] join t id ~born =
  show t id;
  if born <= t.print then begin
    let price = Orders.price t.book id in
    if price = t.clearing || is_through t (Orders.side t.book id) price then begin
      t.absent.(t.absences) <- id;
      t.absences <- t.absences + 1
    end
  end

let[@zero_alloc] add t m =
  let id = Decoder.order_id m in
  let side =
    match Decoder.side m with
    | 'B' -> Depth.Bid
    | 'S' -> Ask
    | _ -> invalid_arg "Itch.Stock: bad side"
  in
  let born = place t id in
  Orders.add t.book ~id ~side ~price:(Decoder.price m) ~qty:(Decoder.qty m) ~born;
  join t id ~born

let[@zero_alloc] replace t m =
  let id = Decoder.order_id m and new_id = Decoder.new_id m in
  if new_id = id then invalid_arg "Itch.Stock: reference number used before";
  let settled = settling_all t id and born = place t new_id in
  Orders.replace t.book ~id ~new_id ~price:(Decoder.price m) ~qty:(Decoder.qty m) ~born;
  settle t settled;
  join t new_id ~born

let[@zero_alloc] reduce t m =
  let id = Decoder.order_id m and qty = Decoder.qty m in
  let settled = settling t id qty in
  Orders.reduce t.book ~id ~qty;
  settle t settled

let[@zero_alloc] remove t m =
  let id = Decoder.order_id m in
  let settled = settling_all t id in
  Orders.remove t.book ~id;
  settle t settled

let[@inline] side = function Depth.Bid -> Hindsight.Buy | Ask -> Sell

(* The tick a price between two counts as: the one further from the other
   side. Only an order at that tick beats it exactly when it should. *)
let[@inline] on_grid t side price =
  match side with
  | Hindsight.Buy -> if price = min_int then price else price / t.tick
  | Sell -> if price = max_int then price else (price / t.tick) + if price mod t.tick = 0 then 0 else 1

(* The other side came to a resting order at [price], or past it. Queued
   orders at that tick are released if born before [born]; at 0, none. *)
let[@inline] traded t h side ~price ~born ~lots =
  Hindsight.executed h ~side ~price:(on_grid t side price) ~born:(if price mod t.tick = 0 then born else 0) ~lots

let[@inline] in_bulk m = match Decoder.kind m with 'C' -> Decoder.printable m = 'N' | _ -> false
let[@inline] is_ordinary m = match Decoder.kind m with 'Q' | 'H' | 'h' -> false | _ -> not (in_bulk m)

let[@zero_alloc] count_through t side best =
  let d = Orders.depth t.book and price = ref best in
  while is_through t side !price && Depth.size d side !price > 0 do
    t.through <- t.through + Depth.size d side !price;
    price := Depth.next d side !price
  done

let[@zero_alloc] forget_print t =
  t.print <- -1;
  t.through <- 0;
  t.absences <- 0

(* A reopening's print: every order through it should have traded. *)
let[@zero_alloc] reopen t price =
  forget_print t;
  t.print <- t.events;
  t.clearing <- price;
  count_through t Bid (Depth.best_bid (Orders.depth t.book));
  count_through t Ask (Depth.best_ask (Orders.depth t.book))

(* An order waiting through a halt can sweep as far as its limit.
   Offer it every level left after the first ordinary message, once.
   On the sparse book this costs O(n log n) for n levels. *)
let[@zero_alloc] resume h t d half =
  let side = side half in
  for i = 0 to Depth.count d half - 1 do
    let price = Depth.level d half i in
    Hindsight.rested h ~side ~price:(on_grid t side price) ~lots:(Depth.size d half price)
  done

(* [id] is the order this event showed, if [adds]. *)
let[@zero_alloc] close t h m ~adds id =
  let d = Orders.depth t.book in
  let bid = Depth.best_bid d and ask = Depth.best_ask d and was = t.matching in
  t.matching <- trading t && bid < ask && (was || (t.through = 0 && is_ordinary m));
  if adds then begin
    let side = side (Orders.side t.book id) in
    let price = on_grid t side (Orders.price t.book id) and lots = Orders.qty t.book id in
    Hindsight.resized h ~side ~price ~by:lots;
    if was && t.matching then Hindsight.rested h ~side ~price ~lots
  end;
  if not t.matching then Hindsight.touch h ~bid:min_int ~ask:max_int
  else begin
    if not was then begin
      resume h t d Bid;
      resume h t d Ask
    end;
    Hindsight.touch h ~bid:(on_grid t Buy bid) ~ask:(on_grid t Sell ask)
  end

(* An execution to be printed in bulk is a late piece of the reopening if its
   order was in it. Outside auctions the flag means nothing to us. *)
let[@inline] is_late t m id ~side ~shown ~price ~born =
  in_bulk m && price = t.clearing && (shown = price || is_through t side shown) && was_there t id born

let[@zero_alloc] trade t m =
  let id = Decoder.order_id m and qty = Decoder.qty m in
  let of_book = Orders.side t.book id and shown = Orders.price t.book id and born = Orders.born t.book id in
  let price = match Decoder.kind m with 'C' -> Decoder.price m | _ -> shown in
  let settled = settling t id qty in
  Orders.execute t.book ~id ~qty;
  settle t settled;
  match t.hindsight with
  | None -> ()
  | Some h ->
      ignore (Hindsight.begin_event h : int);
      let maker = side of_book in
      Hindsight.resized h ~side:maker ~price:(on_grid t maker shown) ~by:(-qty);
      if is_late t m id ~side:of_book ~shown ~price ~born then begin
        if price = shown && price mod t.tick = 0 then Hindsight.allotted h ~side:maker ~price:(price / t.tick) ~born ~lots:qty
      end
      else traded t h maker ~price ~lots:qty ~born:(if price = shown then born else 0);
      close t h m ~adds:false id

let[@zero_alloc] record t m old_side old_price removed =
  match t.hindsight with
  | None -> ()
  | Some h -> (
      ignore (Hindsight.begin_event h : int);
      if removed > 0 then Hindsight.resized h ~side:old_side ~price:old_price ~by:(-removed);
      match Decoder.kind m with
      | 'A' | 'F' -> close t h m ~adds:true (Decoder.order_id m)
      | 'U' -> close t h m ~adds:true (Decoder.new_id m)
      | 'Q' ->
          if Decoder.qty m > 0 then begin
            traded t h Buy ~price:(Decoder.price m) ~born:0 ~lots:max_int;
            traded t h Sell ~price:(Decoder.price m) ~born:0 ~lots:max_int;
            if not t.matching then reopen t (Decoder.price m)
          end;
          close t h m ~adds:false 0
      | _ -> close t h m ~adds:false 0)

let[@inline] check_room t =
  match t.hindsight with
  | Some h when Hindsight.frozen h -> invalid_arg "Itch.Stock: the record is frozen"
  | Some h when Hindsight.length h = Hindsight.capacity -> invalid_arg "Itch.Stock: too many events"
  | _ -> ()

(* Orders checks individual levels. Several can share a grid tick.
   Each message adds at most 32 bits of shares, so only very long
   records can overflow a tick. Credit the old size on a replacement. *)
let[@zero_alloc] check_grid t m old_side old_price removed =
  match t.hindsight with
  | Some h when t.tick > 1 && t.events >= max_int / 0xffff_ffff ->
      let side = if removed > 0 then old_side else if Decoder.side m = 'B' then Hindsight.Buy else Sell in
      let price = on_grid t side (Decoder.price m) in
      let credit = if price = old_price then removed else 0 in
      let size = Hindsight.size h ~at:(t.events - 1) ~side ~price in
      if Decoder.qty m > max_int - (size - credit) then invalid_arg "Itch.Stock: tick overflow"
  | _ -> ()

let[@zero_alloc] is_event m =
  match Decoder.kind m with
  | 'A' | 'F' | 'E' | 'C' | 'X' | 'D' | 'U' | 'Q' | 'H' -> true
  | 'h' -> Decoder.halt_market m = 'Q'
  | _ -> false

let[@zero_alloc] apply t m =
  is_event m && begin
    check_room t;
    (match Decoder.kind m with
     | 'E' | 'C' -> trade t m
     | kind ->
         (* A removal or replacement can erase the last trace of its price. *)
         let #(old_side, old_price, removed) =
           match t.hindsight, kind with
           | Some _, ('X' | 'D' | 'U') ->
               let id = Decoder.order_id m in
               let side = side (Orders.side t.book id) in
               let qty = if kind = 'X' then Decoder.qty m else Orders.qty t.book id in
               #(side, on_grid t side (Orders.price t.book id), qty)
           | _ -> #(Hindsight.Buy, 0, 0)
         in
         (match kind with
          | 'A' | 'F' -> check_grid t m old_side old_price removed; add t m
          | 'U' -> check_grid t m old_side old_price removed; replace t m
          | 'X' -> reduce t m
          | 'D' -> remove t m
          | 'H' -> t.released <- Decoder.trading_state m = 'T'; if not t.released then forget_print t
          | 'h' -> t.operating <- Decoder.halt_action m = 'T'; if not t.operating then forget_print t
          | _ -> ());
         record t m old_side old_price removed);
    t.events <- t.events + 1;
    true
  end
