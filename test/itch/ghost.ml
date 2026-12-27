(* What would have become of one tiny order, from the messages alone: no
   births, no index and none of the library's books. The exchange numbers
   orders as they are entered, so everyone numbered up to the newest order
   shown by the ghost's placement is ahead of it, whenever they are shown. An
   order entered by then with a higher number, but shown later, ought to be
   ahead too. Nothing in the messages gives it away. *)

type order = { side : Hindsight.side; price : int; qty : int }
type trade = {
  id : int;
  maker : order;
  at : int;  (* the price traded *)
  late : bool;  (* part of a reopening already printed *)
}

type event = {
  trade : trade option;
  cross : int option;
  bid : int;  (* after the event; min_int and max_int while nothing can match *)
  ask : int;
  newest : int;  (* the highest order number so far *)
  jumped : bool;
    (* a trade at the maker's own limit passed over an earlier order. A reopening's
       executions happen at once and are reported in any order. *)
}

module Ints = Map.Make (Int)

type t = {
  mutable live : order Ints.t;
  mutable bids : int Ints.t Ints.t;  (* price -> id -> qty *)
  mutable asks : int Ints.t Ints.t;
  mutable action : bool;  (* the last H said trading *)
  mutable stopped : bool;  (* the last h for Nasdaq said halted *)
  mutable matching : bool;
  mutable print : (int * order Ints.t) option;  (* the last reopening since a halt: its price and the book *)
  mutable newest : int;
}

let create () = { live = Ints.empty; bids = Ints.empty; asks = Ints.empty; action = false; stopped = false; matching = false; print = None; newest = min_int }
let better side a b = match side with Hindsight.Buy -> a > b | Sell -> a < b
let half t = function Hindsight.Buy -> t.bids | Sell -> t.asks
let queue t side price = Option.value ~default:Ints.empty (Ints.find_opt price (half t side))

let set_queue t side price q =
  let h = if Ints.is_empty q then Ints.remove price (half t side) else Ints.add price q (half t side) in
  match side with Buy -> t.bids <- h | Sell -> t.asks <- h

let add t id o =
  t.live <- Ints.add id o t.live;
  t.newest <- Int.max t.newest id;
  set_queue t o.side o.price (Ints.add id o.qty (queue t o.side o.price))

let take t id qty =
  let o = Ints.find id t.live in
  let q = queue t o.side o.price in
  assert (qty <= o.qty);
  if qty = o.qty then begin
    t.live <- Ints.remove id t.live;
    set_queue t o.side o.price (Ints.remove id q)
  end
  else begin
    t.live <- Ints.add id { o with qty = o.qty - qty } t.live;
    set_queue t o.side o.price (Ints.add id (o.qty - qty) q)
  end

let in_print t id =
  match t.print with Some (price, there) when Ints.mem id there -> Some price | _ -> None

(* Orders the reopening must have taken but has not yet reported. *)
let unsettled t =
  match t.print with
  | None -> false
  | Some (price, _) ->
      let of_side side =
        Ints.exists (fun p ids -> better side p price && Ints.exists (fun id _ -> in_print t id <> None) ids) (half t side)
      in
      of_side Buy || of_side Sell

let step t m =
  let open Itch in
  let trade = ref None and cross = ref None and jumped = ref false in
  let bulk = kind m = 'C' && printable m = 'N' in
  let order side = { side; price = price m; qty = qty m } in
  (match kind m with
   | 'A' | 'F' -> add t (order_id m) (order (if side m = 'B' then Buy else Sell))
   | 'E' | 'C' ->
       let id = order_id m in
       let maker = Ints.find id t.live in
       let at = if kind m = 'C' then price m else maker.price in
       let late = bulk && in_print t id = Some at && not (better maker.side at maker.price) in
       trade := Some { id; maker; at; late };
       jumped := (not (bulk && (late || not t.matching))) && at = maker.price && fst (Ints.min_binding (queue t maker.side at)) < id;
       take t id (qty m)
   | 'X' -> take t (order_id m) (qty m)
   | 'D' -> take t (order_id m) (Ints.find (order_id m) t.live).qty
   | 'U' ->
       let old = Ints.find (order_id m) t.live in
       take t (order_id m) old.qty;
       add t (new_id m) (order old.side)
   | 'Q' ->
       if qty m > 0 then begin
         cross := Some (price m);
         if not t.matching then t.print <- Some (price m, t.live)
       end
   | 'H' -> t.action <- trading_state m = 'T'
   | 'h' -> assert (halt_market m = 'Q'); t.stopped <- halt_action m = 'H'
   | _ -> assert false);
  let bid = match Ints.max_binding_opt t.bids with Some (p, _) -> p | None -> min_int in
  let ask = match Ints.min_binding_opt t.asks with Some (p, _) -> p | None -> max_int in
  if t.stopped || not t.action then (match kind m with 'H' | 'h' -> t.print <- None | _ -> ());
  if t.stopped || (not t.action) || bid >= ask then t.matching <- false
  else if not (t.matching || bulk || String.contains "QHh" (kind m) || unsettled t) then t.matching <- true;
  let bid, ask = if t.matching then bid, ask else min_int, max_int in
  { trade = !trade; cross = !cross; bid; ask; newest = t.newest; jumped = !jumped }

let touched e side price = match side with Hindsight.Buy -> price >= e.ask | Sell -> price <= e.bid

let meets newest side price e =
  touched e side price
  || (match e.cross with Some p -> better side price p | None -> false)
  ||
  match e.trade with
  | Some { id; maker; at; late } ->
      maker.side = side && ((better side price at && not late) || (price = at && at = maker.price && id > newest))
  | None -> false

(* The answer Hindsight.fill owes. *)
let fate events ~at ~side ~price =
  if touched events.(at) side price then Hindsight.marketable
  else begin
    let newest = events.(at).newest and e = ref (at + 1) in
    while !e < Array.length events && not (meets newest side price events.(!e)) do incr e done;
    if !e = Array.length events then Hindsight.never else !e
  end
