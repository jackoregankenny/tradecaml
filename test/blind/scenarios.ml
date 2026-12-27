open Market
open Simulator
open Blind

let decide seed =
  let rng = Random.State.make [| seed; 17 |] in
  let draw n = Random.State.int rng n in
  fun v ->
    let p = draw 11 - 5 and size = 1 + draw 14 in
    let b = v.bid and a = v.ask and x = v.bid_size and y = v.ask_size in
    match draw 27 with
    | 0 -> b, x, a, y
    | 1 | 2 | 18 | 19 | 20 -> b, x + size, a, y + size
    | 3 | 4 -> b, x / 2, a, y / 2
    | 5 -> b, size, a, draw 10
    | 6 | 7 -> p, x, p + 1, y
    | 8 | 9 -> no_bid, 0, no_ask, 0
    | 10 -> no_bid, 0, a, y
    | 11 -> b, x, no_ask, 0
    | 12 | 13 -> 6, 20, no_ask, 0
    | 14 | 15 -> no_bid, 0, -6, 20
    | 21 | 22 -> 8, size, no_ask, 0
    | 23 | 24 -> no_bid, 0, -8, size
    | 16 | 25 | 26 -> v.seen.bid, size, v.seen.ask, size
    | _ -> p, size, p + 1, 1 + draw 12

let random_ladder seed =
  let rng = Random.State.make [| seed; 31 |] in
  let draw n = Random.State.int rng n in
  let size () = 1 + draw 9 in
  let limit = match seed mod 4 with 0 -> Some 7 | 1 -> Some 19 | _ -> None in
  fun v ->
    let mid = draw 11 - 5 in
    let change side old =
      let tick = if side = Hindsight.Buy then -1 else 1 in
      let level i = (if tick < 0 then mid else mid + 1) + i * tick in
      let fresh () = List.init (2 + draw 4) (fun i -> level i, size ()) in
      let orders = match old, draw 13 with
        | _, 0 -> []
        | [], _ -> fresh ()
        | _, 1 -> old
        | _, 2 -> List.map (fun (p, n) -> p, n + size ()) old
        | _, 3 -> List.map (fun (p, n) -> p, n / 2) old
        | _ :: rest, 4 -> rest
        | (p, _) :: _, 5 -> (p, size ()) :: old
        | _, 6 -> (level (draw 6), size ()) :: old
        | _, (7 | 8) -> List.map (fun (p, n) -> p + tick, n) old
        | _ -> fresh ()
      in
      let orders = List.filter (fun (p, _) -> abs p <= 18) orders in
      let orders = if draw 4 = 0 then
          (no_bid, size ()) :: (no_ask, size ()) :: (level 0, 0) :: (level 1, -3) :: orders
        else orders in
      if draw 2 = 0 then List.rev orders else orders
    in
    let bids = change Buy v.bids_at and asks = change Sell v.asks_at in
    let bids, asks = match normalize Buy bids, normalize Sell asks with
      | (b, _) :: _, (a, _) :: _ when b >= a -> if draw 2 = 0 then [], asks else bids, []
      | _ -> bids, asks
    in
    let limit = match seed mod 4 with
      | 2 -> (match draw 4 with 0 -> None | 1 -> Some max_int | _ -> Some (draw 17))
      | _ -> limit
    in
    { bids; asks; limit }

exception Difference of view * view

(* [Pure] leaves out structural equality. These records are plain data. *)
external same : ('a : immutable_data). 'a -> 'a -> bool @@ stateless = "%equal"

let observe (rest, history) (p @ local) =
  let open Pure in
  let open Past in
  let rec prices price bids asks =
    if price < -20 then bids, asks
    else
      let b = bid_at p ~price and a = ask_at p ~price in
      prices (price - 1) (if b = 0 then bids else (price, b) :: bids)
        (if a = 0 then asks else (price, a) :: asks)
  in
  let bids, asks_at = prices 20 [] [] in
  let rec reverse acc = function [] -> acc | x :: xs -> reverse (x :: acc) xs in
  let bids_at = reverse [] bids in
  let v = { bids_at; asks_at; event = event p; time = time p; seen = seen p; position = position p;
            cash = cash p; bid = bid p; bid_size = bid_size p;
            ask = ask p; ask_size = ask_size p;
            can_buy = can_buy p ~limit:min_int, can_buy p ~limit:0, can_buy p ~limit:3,
                       can_buy p ~limit:20, can_buy p ~limit:max_int;
            can_sell = can_sell p ~limit:min_int, can_sell p ~limit:0, can_sell p ~limit:3,
                       can_sell p ~limit:20, can_sell p ~limit:max_int } in
  let quote =
    match !rest with
    | [] -> failwith "extra step"
    | (want, quote) :: tail ->
        if not (same v want) then raise (Difference (want, v));
        rest := tail;
        quote
  in
  history := v.seen :: !history;
  let rec check n (items : seen list) =
    match items with
    | [] -> ()
    | head :: tail ->
        if not (same (ago p n) head) then failwith "ago";
        check (n + 1) tail
  in
  check 0 !history;
  let rec lookup time (items : seen list) =
    match items with
    | [] -> failwith "empty history"
    | [first] -> first
    | head :: tail -> if head.time <= time then head else lookup time tail
  in
  let verify time =
    if not (same (as_of p ~time) (lookup time !history)) then failwith "as_of"
  in
  verify v.time;
  verify min_int;
  if v.time > min_int then verify (v.time - 1);
  quote

let observer (steps : (view * wants) list) (prefix : seen list) =
  let open Pure in
  strategy ~start:(fun () -> ref steps, ref prefix) (fun state p ->
      let bid, bid_size, ask, ask_size = match observe state p with
      | { bids = [bid, bid_size]; asks = [ask, ask_size]; limit = None } -> bid, bid_size, ask, ask_size
      | _ -> failwith "expected a single quote"
      in
      #{ bid; bid_size; ask; ask_size })

let ladder_observer (steps : (view * wants) list) (prefix : seen list) =
  let open Pure in
  ladder ~start:(fun () -> ref steps, ref prefix) (fun state p quotes ->
      let want = observe state p in
      let rec emit buy = function
        | [] -> ()
        | (price, lots) :: rest ->
            if buy then Quotes.bid quotes ~price ~lots else Quotes.ask quotes ~price ~lots;
            emit buy rest
      in
      emit true want.bids;
      emit false want.asks;
      match want.limit with None -> () | Some n -> Quotes.limit quotes 0; Quotes.limit quotes n)
