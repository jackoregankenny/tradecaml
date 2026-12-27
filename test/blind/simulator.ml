open Hindsight
open Market

type levels = (int * int) list
type wants = { bids : levels; asks : levels; limit : int option }

let single (b, x, a, y) = { bids = [b, x]; asks = [a, y]; limit = None }
let by_price s a b = if s = Buy then compare b a else compare a b

let normalize side orders =
  let add prices (p, n) =
    if n <= 0 || p = min_int || p = max_int then prices
    else
      let old = Option.value ~default:0 (List.assoc_opt p prices) in
      (p, n + old) :: List.remove_assoc p prices
  in
  List.fold_left add [] orders |> List.sort (fun (p, _) (q, _) -> by_price side p q)

type view = {
  event : int;
  time : int;
  seen : seen;
  position : int;
  cash : int;
  bid : int;
  bid_size : int;
  ask : int;
  ask_size : int;
  bids_at : levels;
  asks_at : levels;
  can_buy : int * int * int * int * int;
  can_sell : int * int * int * int * int;
}

(* The client keeps each order it has sent. Both instructions and the
   client's latest request include lots already filled on that order. *)
type ticket = {
  mutable number : int;
  mutable sent_at : int;
  mutable behind : int;
  direction : side;
  mutable limit : int;
  mutable total : int;
  mutable filled : int;
  mutable refused : bool;
}

type request = New of int * int | Reduce_to of int | Move of int * int | Withdraw
type message = { arrival : int64; serial : int; ticket : ticket; request : request }

let wanted t = if t.refused then 0 else max 0 (t.total - t.filled)
let sum f = List.fold_left (fun n x -> n + f x) 0

let waited = ref 0 and between = ref 0 and blocked = ref 0 and short = ref 0

let held_up = ref 0 and several = ref 0 and better_ahead = ref 0
let tightened = ref 0 and too_dear = ref 0
let top_to_bottom = ref 0 and limited = ref 0 and some_rest = ref 0 and windfalls = ref 0

let run_ladder events ~first ~stop ~post_only ~delay decide =
  let book = create_book () and flight = Queue.create () and tickets = ref [] in
  let sent = ref 0 and bought = ref 0 and sold = ref 0 and cash = ref 0 in
  let refused = ref 0 and taken = ref 0 and last = ref 0 in
  let trades = ref [] and steps = ref [] in
  let active side =
    List.filter (fun t -> t.direction = side && wanted t > 0) !tickets
    |> List.sort (fun a b ->
        let c = by_price side a.limit b.limit in
        if c <> 0 then c else compare a.sent_at b.sent_at)
  in
  let quote side =
    let prices = normalize side (List.map (fun t -> t.limit, wanted t) (active side)) in
    let best = match prices with [] -> empty side | (p, _) :: _ -> p in
    best, sum snd prices, prices
  in
  let exposure side =
    let resting = sum (fun m -> if m.id < 0 && m.side = side then m.qty else 0) book.orders in
    let incoming = Queue.fold (fun n m ->
        match m.request with
        | New (_, lots) when m.ticket.direction = side -> n + lots
        | _ -> n) 0 flight in
    let held = if side = Buy then !bought - !sold else !sold - !bought in
    Int64.add (Int64.of_int held) (Int64.of_int (resting + incoming))
  in
  let send time side prices cap =
    let arrival = Int64.add (Int64.of_int time) (Int64.of_int delay) in
    let post ticket request =
      incr sent;
      Queue.add { arrival; serial = !sent; ticket; request } flight
    in
    let orders = active side in
    (* A limit below what could already trade leaves less to want. *)
    let prices = match cap with
      | Some l when exposure side > Int64.of_int l ->
          let held = if side = Buy then !bought - !sold else !sold - !bought in
          let left = ref (Int64.to_int (max 0L (min (Int64.of_int max_int)
                                                  (Int64.sub (Int64.of_int l) (Int64.of_int held))))) in
          incr tightened;
          List.filter_map (fun (p, n) ->
              let n = min n !left in
              left := !left - n;
              if n = 0 then None else Some (p, n)) prices
      | _ -> prices
    in
    let needs = List.map (fun (p, n) ->
        let here = List.filter (fun t -> t.limit = p) orders in
        let extra = ref (sum wanted here - n) in
        List.iter (fun t ->
            if !extra > 0 then begin
              let cut = min !extra (wanted t) in
              t.total <- t.total - cut;
              post t (Reduce_to t.total);
              extra := !extra - cut
            end) (List.rev here);
        p, ref (- !extra)) prices in
    List.iter (fun t ->
        if not (List.mem_assoc t.limit needs) then
          let room_for lots = List.find_opt (fun (_, n) -> !n >= lots) needs in
          let whole = room_for (wanted t) in
          match if whole = None then room_for 1 else whole with
          | None -> t.total <- t.filled; post t Withdraw
          | Some (p, n) ->
              let keep = min (wanted t) !n in
              n := !n - keep;
              t.total <- t.filled + keep;
              t.limit <- p;
              post t (Move (p, t.total));
              t.sent_at <- !sent) orders;
    let room = match cap with
      | None -> max_int
      | Some l -> Int64.to_int (max 0L (min (Int64.of_int max_int) (Int64.sub (Int64.of_int l) (exposure side))))
    in
    let spare = ref room in
    List.iter (fun (p, n) ->
        let q = min !spare !n in
        if q < !n then incr limited;
        if q > 0 then begin
          let t = { number = -1 - !sent; direction = side; limit = p; sent_at = !sent + 1;
                    total = q; filled = 0; refused = false; behind = 0 } in
          tickets := t :: !tickets;
          post t (New (p, q));
          spare := !spare - q
        end) needs
  in
  (* Let every order on the book trade now, and each new order on arrival,
     just before any reduction or cancel. Moves never add lots. The next
     quote can reuse the lots still wanted, but only those. *)
  let room side reuse =
    let worst = exposure side in
    let can limit =
      let limit = Int64.of_int limit in
      if limit < Int64.add worst (Int64.of_int min_int) then min_int
      else
        let spare = Int64.sub limit worst in
        let reuse = if spare < 0L then 0 else reuse in
        Int64.to_int (min (Int64.of_int max_int) (Int64.add spare (Int64.of_int reuse)))
    in
    can min_int, can 0, can 3, can 20, can max_int
  in
  let fill e t price lots on_arrival =
    assert (lots > 0 && not t.refused);
    t.filled <- t.filled + lots;
    let side = t.direction in
    (match !trades with
     | (i, s, p, n, a) :: rest when (i, s, p, a) = (e, side, price, on_arrival) ->
         trades := (e, side, price, n + lots, on_arrival) :: rest
     | rest -> trades := (e, side, price, lots, on_arrival) :: rest);
    last := price;
    if on_arrival then taken := !taken + lots;
    match side with
    | Buy -> bought := !bought + lots; cash := !cash - price * lots
    | Sell -> sold := !sold + lots; cash := !cash + price * lots
  in
  let had = Hashtbl.create 8 in
  let gone s p = Option.value ~default:0 (Hashtbl.find_opt had (s, p)) in
  let remember s p n = Hashtbl.replace had (s, p) (gone s p + n) in
  let levels side =
    if book.halted then [] else
    public book side |> List.map (fun m -> m.price)
    |> List.sort_uniq (if side = Buy then Fun.flip Int.compare else Int.compare)
    |> List.map (fun p -> p, showing book side p - gone side p)
    |> List.filter (fun (_, n) -> n > 0)
  in
  let waiting = Hashtbl.create 8 in
  let ticket m = List.find (fun t -> t.number = m.id) !tickets in
  let at_least s p q = not (better s q p) in
  let count s p =
    Hashtbl.fold (fun (side, price) lots n ->
        if side = s && at_least s price p then max n lots else n) waiting 0
  in
  (* The rule forgets a price as soon as it empties, even in the event
     that displaced the orders. Existing orders keep their own place. *)
  let remember_people s p ~least more =
    let n = max least (count s p) + more in
    Hashtbl.filter_map_inplace (fun (side, price) lots ->
        Some (if side = s && better s p price then lots + more else lots)) waiting;
    if n > 0 && showing book s p > 0 then Hashtbl.replace waiting (s, p) n
  in
  let missed = Hashtbl.create 2 in
  let market e action =
    let executions = ref [] and rests = ref [] in
    let traded m qty = executions := { m with qty } :: !executions in
    let rest s p q = rests := (s, p, q) :: !rests in
    step ~traded ~rest book e action;
    Hashtbl.clear missed;
    Hashtbl.filter_map_inplace (fun (s, p) n ->
        match min n (showing book s p) with 0 -> None | k -> Some k) had;
    let sweep side =
      let opposite = other side in
      let ours = List.filter (fun m -> m.side = side && m.id < 0) book.orders |> List.sort priority in
      let public = List.filter (fun m -> m.side = side) !executions in
      let offers = List.filter_map (fun (s, p, q) ->
          if s = opposite then Some (p, min q (showing book s p - gone s p), q)
          else None) !rests |> List.sort (fun (p, _, _) (q, _, _) -> by_price opposite p q) in
      let eligible p (q, _, _) = at_least side p q in
      let available p = sum (fun ((_, n, _) as o) -> if eligible p o then n else 0) offers in
      let reached = ref [] and used = ref 0 in
      (* What we trade in an auction is lost by somebody at its price. *)
      let worst = ref (match action with Auction q -> Some q | _ -> None) in
      let through p = match action with Auction q -> better side p q | _ -> false in
      let allotted p = match action with Allot (_, q, _) -> p = q | _ -> true in
      (* Walk the line of recorded makers and our orders. A negative
         balance means a maker in between missed part of its execution.
         Displaced people stand in front of each of our orders. Pay that
         block before us, but don't charge it again at the next order. *)
      let balance = ref (sum (fun m -> m.qty) public) in
      let snapshots = ref [] and turns = ref [] and previous = ref (empty side) and better_fills = ref 0 in
      let visit m =
        if m.id >= 0 then begin
          balance := !balance - m.qty;
          worst := (match !worst with Some p when better side m.price p -> Some p | _ -> Some m.price)
        end else begin
          let t = ticket m and p = m.price in
          let makers = if allotted p then !balance + !used else 0 in
          if p <> !previous then (previous := p; better_fills := !used);
          let fresh = available p and raw = sum (fun ((_, _, q) as o) -> if eligible p o then q else 0) offers in
          let before = t.behind in
          let left = if through p then max_int else makers + fresh - !used in
          let after_people = max 0 (left - before) in
          let n = min m.qty after_people in
          if makers > 0 || raw > 0 || through p then reached := (p, before) :: !reached;
          if left < 0 && !used > 0 then incr between;
          if n < m.qty && left + raw - fresh > before + n then incr blocked;
          if n < m.qty && left + !better_fills > before + n then incr held_up;
          if n > 0 then begin
            fill e t p n false;
            m.qty <- m.qty - n;
            balance := !balance - n;
            used := !used + n
          end;
          snapshots := (t, p, before, fresh, max 0 (before - left)) :: !snapshots;
          turns := (p, before, n) :: !turns
        end
      in
      List.iter visit (List.sort priority (public @ ours));
      (* Only events reaching one of our orders count. With two public
         bids at 10 and ours at 11 and 9, sell one at 10 then two more.
         The last sell rests one that the displaced buyer would take.
         The rule leaves it available and our 9 behind one. Count only
         immediate takes of this same-price remainder as windfalls. *)
      if !reached = [] then
        List.iter (fun (p, n, _) ->
            if List.exists (fun m -> m.price = p) public then
              match Hashtbl.find_opt waiting (side, p) with
              | None -> ()
              | Some k -> Hashtbl.replace missed (opposite, p) (min n k)) offers;
      Hashtbl.filter_map_inplace (fun (s, p) n ->
          if s = side && showing book s p = 0 then None else Some n) waiting;
      match ours, !reached with
      | first :: _, (last_reached, _) :: rest ->
          if List.exists (fun (p, _) -> p <> last_reached) rest then incr several;
          if available first.price > 0 && List.exists (fun m -> available m.price = 0) ours then incr some_rest;
          let ahead_at r =
            match List.find_opt (fun (_, p, _, _, _) -> at_least side p r) !snapshots with
            | None -> 0
            | Some (_, _, before, _, _) -> before
          in
          (* Hand out what came to rest, cheapest first. People further down
             the line can't pay more than the order they stand ahead of. *)
          let resting = List.map (fun (p, n, _) -> p, ref n) offers in
          let consumed = ref 0 and people = ref 0 in
          List.iter (fun (limit, ahead, n) ->
              let wanting = ref (max 0 (ahead - !people) + n) in
              people := max !people ahead;
              List.iter (fun (q, lots) ->
                  let k = if at_least side limit q then min !lots !wanting else 0 in
                  if k = 0 && !lots > 0 && !wanting > 0 then incr too_dear;
                  if k > 0 then remember opposite q k;
                  lots := !lots - k;
                  wanting := !wanting - k;
                  consumed := !consumed + k) resting) (List.rev !turns);
          let consumed = !consumed in
          (* A resting lot used up higher in the line cannot leave a
             displaced maker further down, even beyond its own limit. *)
          List.iter (fun (t, _, _, fresh, debt) ->
              t.behind <- max 0 (debt - max 0 (consumed - fresh))) !snapshots;
          Option.iter (fun r ->
              remember_people side r ~least:(ahead_at r) (max 0 (!used - consumed))) !worst;
          (* Only our own trades make people wait. *)
          let traded = if side = Buy then !bought else !sold in
          List.iter (fun (t, _, _, _, _) -> assert (t.behind <= traded)) !snapshots;
          Hashtbl.iter (fun (s, _) n -> assert (s <> side || n <= traded)) waiting
      | _ -> ()
    in
    sweep Buy;
    sweep Sell;
    book.orders <- List.filter (fun m -> m.qty > 0) book.orders
  in
  let deliver e { ticket = t; request; serial; _ } =
    let side = t.direction in
    let leave m =
      if t.behind > 0 then remember_people side m.price ~least:t.behind 0;
      drop book t.number
    in
    let enter price lots =
      t.number <- -serial;
      let others = List.filter (fun m -> m.side = side && m.id < 0 && at_least side m.price price) book.orders
                   |> List.sort priority in
      let people = count side price in
      let previous = match List.rev others with [] -> 0 | m :: _ -> (ticket m).behind in
      (* The rule uses the larger count. These can be the same people. *)
      t.behind <- max people previous;
      let offers = List.filter (fun (p, _) -> not (better side p price)) (levels (other side)) in
      if post_only && offers <> [] then (t.refused <- true; incr refused)
      else begin
        let left = ref lots in
        List.iter (fun (p, n) ->
            if !left > 0 then begin
              let q = min n !left in
              fill e t p q true;
              let key = other side, p in
              (match Hashtbl.find_opt missed key with
               | Some k when k > 0 -> incr windfalls; Hashtbl.replace missed key (k - q)
               | _ -> ());
              remember (other side) p q;
              assert (gone (other side) p <= showing book (other side) p);
              left := !left - q
            end) offers;
        if !left > 0 then begin
          let m = { id = t.number; side; price; born = e; qty = !left } in
          if t.behind > 0 then incr waited;
          if people > Option.value ~default:0 (Hashtbl.find_opt waiting (side, price)) then incr better_ahead;
          book.orders <- m :: book.orders
        end
      end
    in
    match request with
    | New (p, q) -> enter p q
    | _ ->
        match List.find_opt (fun m -> m.id = t.number) book.orders with
        | None -> ()
        | Some m ->
            match request with
            | Withdraw -> leave m
            | New _ -> assert false
            | Move (_, total) | Reduce_to total ->
                let left = total - t.filled in
                assert (left <= m.qty);
                if left <= 0 then leave m
                else match request with
                  | Move (p, _) ->
                      leave m;
                      let others = List.filter (fun x -> x.id < 0 && x.side = side) book.orders in
                      if others <> [] && List.for_all (fun x ->
                          better side m.price x.price && better side x.price p) others then incr top_to_bottom;
                      enter p left
                  | _ -> m.qty <- left
  in
  let check () =
    let position = ref 0 and balance = ref 0 in
    List.iter (fun (_, s, p, q, _) ->
        let change = if s = Buy then q else -q in
        position := !position + change;
        balance := !balance - change * p) !trades;
    assert (!position = !bought - !sold && !balance = !cash);
    assert (sum (fun t -> t.filled) !tickets = !bought + !sold)
  in
  for event = 0 to stop - 1 do
    let time, action = events.(event) in
    market event action;
    if event >= first then begin
      check ();
      let seen = { number = event; time; bid = best book Buy; ask = best book Sell } in
      let bid, bid_size, bids_at = quote Buy and ask, ask_size, asks_at = quote Sell in
      let v = { event; time; seen; position = !bought - !sold; cash = !cash;
                bid; bid_size; ask; ask_size; bids_at; asks_at; can_buy = room Buy bid_size; can_sell = room Sell ask_size } in
      let q = decide v in
      steps := (v, q) :: !steps;
      let bids = normalize Buy q.bids and asks = normalize Sell q.asks in
      (match bids, asks with
       | (b, _) :: _, (a, _) :: _ when b >= a -> invalid_arg "crossed ladder"
       | _ -> ());
      send time Buy bids q.limit;
      send time Sell asks q.limit;
      while not (Queue.is_empty flight) &&
            (let { arrival; _ } = Queue.peek flight in
             if event + 1 = stop then arrival <= Int64.of_int time
             else arrival < Int64.of_int (fst events.(event + 1))) do
        deliver event (Queue.take flight)
      done
    end
  done;
  check ();
  let closing, unclosed =
    let position = !bought - !sold in
    let rec close left price = function
      | [] -> left * price, left
      | (p, n) :: rest ->
          let q = min n left in
          let cost, missing = close (left - q) p rest in
          p * q + cost, missing
    in
    if position > 0 then close position !last (levels Buy)
    else let cost, missing = close (-position) !last (levels Sell) in -cost, missing
  in
  if unclosed > 0 then incr short;
  let value include_all =
    float (sum (fun (_, _, p, q, a) -> if a || include_all then abs p * q else 0) !trades)
  in
  let result : Blind.Result.t =
    { trades = List.length !trades; bought = !bought; sold = !sold; taken = !taken;
      refused = !refused; sent = !sent; cash = !cash; closing; unclosed;
      value = value true; taken_value = value false }
  in
  result, List.rev !trades, List.rev !steps

let run events ~first ~stop ~post_only ~delay decide =
  run_ladder events ~first ~stop ~post_only ~delay (fun v -> single (decide v))
