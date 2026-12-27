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
  can_buy : int * int * int;
  can_sell : int * int * int;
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

let run events ~first ~stop ~post_only ~delay decide =
  let book = ref [] and flight = Queue.create () and tickets = ref [] in
  let sent = ref 0 and bought = ref 0 and sold = ref 0 and cash = ref 0 in
  let refused = ref 0 and taken = ref 0 and last = ref 0 in
  let trades = ref [] and views = ref [] in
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
    let resting = sum (fun m -> if m.id < 0 && m.side = side then m.qty else 0) !book in
    let incoming = Queue.fold (fun n m ->
        match m.request with
        | New (_, lots) when m.ticket.direction = side -> n + lots
        | _ -> n) 0 flight in
    let held = if side = Buy then !bought - !sold else !sold - !bought in
    let worst = held + resting + incoming in
    let can limit =
      if worst > limit then limit - worst else limit - worst + snd (quote side)
    in
    can 0, can 3, can 20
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
    public book side |> List.map (fun m -> m.price)
    |> List.sort_uniq (if side = Buy then Fun.flip Int.compare else Int.compare)
    |> List.map (fun p -> p, showing book side p - gone side p)
    |> List.filter (fun (_, n) -> n > 0)
  in
  let market e action =
    let trade m n =
      let t = List.find (fun t -> t.number = m.id) !tickets in
      fill e t m.price n false;
      m.qty <- m.qty - n
    in
    (* Spend the incoming lots just once, including on the public orders
       ahead of us. Leave those orders alone for the actual replay. *)
    let sweep side eligible lots =
      let left = ref lots and ours = ref 0 in
      let makers = List.filter eligible (queue book side) in
      List.iter (fun m ->
          if !left > 0 then begin
            let n = min m.qty !left in
            left := !left - n;
            if m.id < 0 then begin
              trade m n;
              ours := !ours + n;
              let ahead x =
                x.id >= 0 && (better side x.price m.price ||
                              (x.price = m.price && x.born <= m.born))
              in
              let public_ahead = sum (fun x -> if ahead x then x.qty else 0) makers in
              assert (!ours <= lots - public_ahead)
            end
          end) makers;
      !ours
    in
    let enter side p q =
      let n = sweep (other side) (fun m -> not (better side m.price p)) q in
      step book e action;
      (* Only the remainder that actually rested can be offered again. *)
      List.iter (fun m ->
          if m.id >= 0 && m.born = e then remember side p (min n m.qty)) !book
    in
    (match action with
     | Add (s, p, q) -> enter s p q
     | Replace (id, p, q) -> enter (find book id).side p q
     | Auction p ->
         List.iter (fun s ->
             List.iter (fun m ->
                 if m.id < 0 && better s m.price p then trade m m.qty) (queue book s))
           [Buy; Sell];
         step book e action
     | Allot (s, p, q) ->
         ignore (sweep s (fun m -> m.price = p) q : int);
         step book e action
     | Cancel _ | Reduce _ -> step book e action);
    Hashtbl.filter_map_inplace (fun (s, p) n ->
        match min n (showing book s p) with 0 -> None | k -> Some k) had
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
        if !left > 0 then
          book := { id = t.number; side; price; born = e; qty = !left } :: !book
      end
    in
    match request with
    | New (p, q) -> enter p q
    | Withdraw -> drop book t.number
    | (Move (_, total) | Reduce_to total) as change ->
        match List.find_opt (fun m -> m.id = t.number) !book with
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
      views := v :: !views;
      let (#{ bid; bid_size; ask; ask_size } : Blind.quote) = decide v in
      send time Buy bid bid_size;
      send time Sell ask ask_size;
      while not (Queue.is_empty flight) &&
            (let { arrival; _ } = Queue.peek flight in
             if event + 1 = stop then arrival <= Int64.of_int time
             else arrival < Int64.of_int (fst events.(event + 1))) do
        deliver event (Queue.take flight)
      done
    end
  done;
  check ();
  let closing =
    let position = !bought - !sold in
    let rec close left price = function
      | [] -> left * price
      | (p, n) :: rest ->
          let q = min n left in
          p * q + close (left - q) p rest
    in
    if position > 0 then close position !last (levels Buy)
    else -(close (-position) !last (levels Sell))
  in
  let value include_all =
    float (sum (fun (_, _, p, q, a) -> if a || include_all then abs p * q else 0) !trades)
  in
  let result : Blind.Result.t =
    { trades = List.length !trades; bought = !bought; sold = !sold; taken = !taken;
      refused = !refused; sent = !sent; cash = !cash; closing;
      value = value true; taken_value = value false }
  in
  result, List.rev !trades, List.rev !views
