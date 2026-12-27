open Hindsight
open Market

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
  can_buy : int * int * int * int * int;
  can_sell : int * int * int * int * int;
}

(* The client keeps each order it has sent. Both instructions and the
   client's latest request include lots already filled on that order. *)
type ticket = {
  number : int;
  direction : side;
  mutable limit : int;
  mutable total : int;
  mutable filled : int;
  mutable refused : bool;
}

type request = New of int * int | Reduce_to of int | Move of int * int | Withdraw
type message = { arrival : int64; ticket : ticket; request : request }

let wanted t = if t.refused then 0 else max 0 (t.total - t.filled)
let sum f = List.fold_left (fun n x -> n + f x) 0

let waited = ref 0 and between = ref 0 and blocked = ref 0 and short = ref 0

let run events ~first ~stop ~post_only ~delay decide =
  let book = create_book () and flight = Queue.create () and tickets = ref [] in
  let sent = ref 0 and bought = ref 0 and sold = ref 0 and cash = ref 0 in
  let refused = ref 0 and taken = ref 0 and last = ref 0 in
  let trades = ref [] and steps = ref [] in
  let active side = List.filter (fun t -> t.direction = side && wanted t > 0) !tickets in
  let quote side =
    match active side with
    | [] -> empty side, 0
    | t :: _ as orders -> t.limit, sum wanted orders
  in
  let send time side price lots =
    let arrival = Int64.add (Int64.of_int time) (Int64.of_int delay) in
    let post ticket request =
      incr sent;
      Queue.add { arrival; ticket; request } flight
    in
    let left = ref (if price = empty side then 0 else max 0 lots) in
    (* Keep the oldest orders first. One move can also reduce its order. *)
    List.iter (fun t ->
        let keep = min !left (wanted t) in
        let total = keep + t.filled in
        if keep = 0 then post t Withdraw
        else if price <> t.limit then post t (Move (price, total))
        else if total < t.total then post t (Reduce_to total);
        t.total <- total;
        t.limit <- price;
        left := !left - keep) (List.rev (active side));
    if !left > 0 then begin
      let t = { number = -1 - !sent; direction = side; limit = price;
                total = !left; filled = 0; refused = false } in
      tickets := t :: !tickets;
      post t (New (price, !left))
    end
  in
  (* Let every order on the book trade now, and each new order on arrival,
     just before any reduction or cancel. Moves never add lots. The next
     quote can reuse the lots still wanted, but only those. *)
  let room side =
    let resting = sum (fun m -> if m.id < 0 && m.side = side then m.qty else 0) book.orders in
    let incoming = Queue.fold (fun n m ->
        match m.request with
        | New (_, lots) when m.ticket.direction = side -> n + lots
        | _ -> n) 0 flight in
    let held = if side = Buy then !bought - !sold else !sold - !bought in
    let worst = Int64.add (Int64.of_int held) (Int64.of_int (resting + incoming)) in
    let can limit =
      let limit = Int64.of_int limit in
      if limit < Int64.add worst (Int64.of_int min_int) then min_int
      else
        let spare = Int64.sub limit worst in
        let reuse = if spare < 0L then 0 else snd (quote side) in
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
  (* Copies of the public orders that missed their trades in our queue. *)
  let waiting = ref [] in
  let behind x m = m.id < 0 && m.side = x.side && m.price = x.price && priority x m < 0 in
  let prune () =
    waiting := List.filter (fun x -> x.qty > 0 &&
        (showing book x.side x.price > 0 || List.exists (behind x) book.orders)) !waiting
  in
  let ticket m = List.find (fun t -> t.number = m.id) !tickets in
  let market e action =
    let executions = ref [] and rests = ref [] in
    let traded m qty = executions := { m with qty } :: !executions in
    let rest s p q = rests := (s, p, q) :: !rests in
    step ~traded ~rest book e action;
    Hashtbl.filter_map_inplace (fun (s, p) n ->
        match min n (showing book s p) with 0 -> None | k -> Some k) had;
    let trade m n =
      fill e (ticket m) m.price n false;
      m.qty <- m.qty - n
    in
    let sweep side =
      let ours = List.filter (fun m -> m.id < 0 && m.side = side) book.orders in
      match ours with
      | [] -> ()
      | first :: _ ->
          let price = first.price and opposite = other side in
          let eligible p = not (better side p price) in
          let offers = List.filter_map (fun (s, p, q) ->
              if s = opposite && eligible p then
                Some (p, min q (showing book s p - gone s p), q)
              else None) !rests |> List.sort (fun (p, _, _) (q, _, _) ->
                  if opposite = Buy then compare q p else compare p q) in
          let public = List.filter (fun m -> m.side = side) !executions in
          let left = ref (sum (fun m -> m.qty) public + sum (fun (_, n, _) -> n) offers) in
          let filled = ref 0 and ours_filled = ref false in
          let extra = ref (sum (fun (_, n, q) -> q - n) offers) and blocked_here = ref false in
          (* Run the incoming lots down a single queue. Only public orders
             executed in the record can be reached. Put back what they missed
             in their original places. *)
          let line = List.filter (fun x -> List.exists (behind x) ours) !waiting in
          List.iter (fun m ->
              let q = min !left m.qty in
              left := !left - q;
              if m.id < 0 then begin
                if q > 0 then begin trade m q; ours_filled := true end;
                filled := !filled + q;
                if !extra > 0 && m.qty > 0 then blocked_here := true
              end else if List.memq m public then begin
                if q < m.qty && m.price = price then begin
                  extra := max 0 (!extra - (m.qty - q));
                  if !ours_filled && List.exists (behind m) ours then incr between;
                  waiting := { m with qty = m.qty - q } :: !waiting
                end
              end else begin
                m.qty <- m.qty - q;
                filled := !filled + q;
                extra := max 0 (!extra - m.qty)
              end) (List.sort priority (line @ public @ ours));
          if !blocked_here then incr blocked;
          List.iter (fun (p, n, _) ->
              let q = min !filled n in
              if q > 0 then remember opposite p q;
              filled := !filled - q) offers
    in
    (match action with
     | Auction p ->
         List.iter (fun s ->
             List.iter (fun m ->
                 if m.id < 0 && better s m.price p then trade m m.qty) (queue book s))
           [Buy; Sell]
     | Allot (s, p, _) ->
         if List.exists (fun m -> m.id < 0 && m.side = s && m.price = p) book.orders then sweep s
     | Add _ | Replace _ | Reopen | Batch _ -> sweep Buy; sweep Sell
     | Halt | Cancel _ | Reduce _ -> ());
    book.orders <- List.filter (fun m -> m.qty > 0) book.orders;
    (* Emptying the price releases future arrivals only. *)
    prune ()
  in
  let deliver e { ticket = t; request; _ } =
    let side = t.direction in
    let enter price lots =
      let offers = List.filter (fun (p, _) -> not (better side p price)) (levels (other side)) in
      if post_only && offers <> [] then (t.refused <- true; incr refused)
      else begin
        let left = ref lots in
        List.iter (fun (p, n) ->
            if !left > 0 then begin
              let q = min n !left in
              fill e t p q true;
              remember (other side) p q;
              assert (gone (other side) p <= showing book (other side) p);
              left := !left - q
            end) offers;
        if !left > 0 then begin
          let m = { id = t.number; side; price; born = e; qty = !left } in
          if List.exists (fun x -> behind x m) !waiting then incr waited;
          book.orders <- m :: book.orders
        end
      end
    in
    match request with
    | New (p, q) -> enter p q
    | Withdraw -> drop book t.number
    | (Move (_, total) | Reduce_to total) as change ->
        match List.find_opt (fun m -> m.id = t.number) book.orders with
        | None -> ()
        | Some m ->
            let left = total - t.filled in
            assert (left <= m.qty);
            if left <= 0 then drop book t.number
            else match change with
              | Move (p, _) -> drop book t.number; enter p left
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
      let bid, bid_size = quote Buy and ask, ask_size = quote Sell in
      let v = { event; time; seen; position = !bought - !sold; cash = !cash;
                bid; bid_size; ask; ask_size; can_buy = room Buy; can_sell = room Sell } in
      let (bid, bid_size, ask, ask_size) as q = decide v in
      steps := (v, q) :: !steps;
      send time Buy bid bid_size;
      send time Sell ask ask_size;
      while not (Queue.is_empty flight) &&
            (let { arrival; _ } = Queue.peek flight in
             if event + 1 = stop then arrival <= Int64.of_int time
             else arrival < Int64.of_int (fst events.(event + 1))) do
        deliver event (Queue.take flight);
        prune ()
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
