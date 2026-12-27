open Market
open Simulator
open Blind

let model_only = Sys.argv = [| Sys.argv.(0); "--model" |]
let entries = Boundaries.contents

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

let show_levels levels =
  String.concat "," (List.map (fun (p, n) -> Printf.sprintf "%dx%d" p n) levels)

let show v =
  let room (a, x, y, z, b) = Printf.sprintf "(%d,%d,%d,%d,%d)" a x y z b in
  Printf.sprintf "event %d time %d seen %d/%d/%d/%d position %d cash %d bid %dx%d ask %dx%d buy %s sell %s bids [%s] asks [%s]"
    v.event v.time v.seen.number v.seen.time v.seen.bid v.seen.ask v.position v.cash
    v.bid v.bid_size v.ask v.ask_size (room v.can_buy) (room v.can_sell) (show_levels v.bids_at) (show_levels v.asks_at)

let summary (r : Result.t) =
  Printf.sprintf "trades %d bought %d sold %d taken %d refused %d sent %d cash %d closing %d unclosed %d value %g taken_value %g"
    r.trades r.bought r.sold r.taken r.refused r.sent r.cash r.closing r.unclosed r.value r.taken_value

let describe trades =
  String.concat " " (List.map (fun (e, side, p, n, taken) ->
      Printf.sprintf "%d/%s/%dx%d/%b" e (if side = Hindsight.Buy then "B" else "S") p n taken) trades)

let compare_run ?(law = fun _ _ _ -> ()) ?(make = observer) ~seed ~first ~stop ~delay ~post_only data log (want, trades, steps) (play @ once) =
  let fail a b =
    Printf.ksprintf failwith "seed %d [%d,%d) delay %d post_only %b: expected %s, got %s"
      seed first stop delay post_only a b
  in
  let prefix = List.init first (fun i -> data.(first - i - 1)) in
  let got =
    try play (make steps prefix)
    with Difference (a, b) -> fail (show a) (show b)
  in
  law first steps (entries log);
  if got <> want then fail (summary want) (summary got);
  assert (Result.position got = want.bought - want.sold);
  assert (Result.worth got = want.cash + want.closing);
  if entries log <> trades then fail (describe trades) (describe (entries log))

let properties seed events from =
  let n = Array.length events in
  let cut = Array.fold_left (fun i (time, _) -> if time < from then i + 1 else i) 0 events in
  let whole = if model_only then None else
      let r, data = replay events in
      let day = finish r in
      assert (Day.length day = n);
      Some (day, data, Log.create ())
  in
  let tape = Laws.record events in
  let many = seed mod 5 <> 0 in
  let check delay post_only =
    let model first stop =
      if many then Simulator.run_ladder events ~first ~stop ~delay ~post_only (random_ladder seed)
      else Simulator.run events ~first ~stop ~delay ~post_only (decide seed)
    in
    let all = model 0 n and before = model 0 cut and after = model cut n in
    let law first steps trades =
      let wants = List.map (fun (_, w) -> w.bids, w.asks, w.limit) steps in
      try Laws.check tape events ~delay ~first wants trades
      with exn ->
        Printf.ksprintf failwith "seed %d first %d delay %d post_only %b: %s"
          seed first delay post_only (Printexc.to_string exn)
    in
    match whole with
    | None ->
        let check first (_, trades, steps) = law first steps trades in
        check 0 all;
        check 0 before;
        check cut after
    | Some (day, data, log) ->
        let compare = compare_run ~law ~make:(if many then ladder_observer else observer) ~seed ~delay ~post_only in
        if not many then begin
          let _, _, steps = all in
          let play make =
            let result = run ~log day ~delay ~post_only (make steps []) in
            result, entries log
          in
          let check make =
            try play make with Difference (a, b) ->
              Printf.ksprintf failwith "seed %d delay %d post_only %b: %s vs %s"
                seed delay post_only (show a) (show b)
          in
          if check ladder_observer <> check observer then
            Printf.ksprintf failwith "single quote differs from ladder: seed %d delay %d post_only %b"
              seed delay post_only
        end;
        compare ~first:0 ~stop:n data log all (run ~log day ~delay ~post_only);
        let r, data = replay events in
        let #(day, sealed) = split r ~from in
        assert (Day.length day = cut);
        compare ~first:0 ~stop:cut data log before (run ~log day ~delay ~post_only);
        compare ~first:cut ~stop:n data log after (test ~log sealed ~delay ~post_only)
  in
  List.iter (fun delay -> check delay false; check delay true) [0; 1; 5; max_int]

let cuts () =
  let add = Add (Sell, 1, 1) in
  List.iter (fun events ->
      List.iter (properties 7 events) [min_int; 0; max_int])
    [[||]; [| 0, add |]; [| min_int, add; 0, add; 0, add; max_int, add |]]

(* Check the numbers by hand first, then play the same instructions to Blind. *)
let case ?(delay = 0) ?(post_only = false) events choose expected =
  let stop = Array.length events in
  let (result, trades, _) as model = Simulator.run events ~first:0 ~stop ~delay ~post_only choose in
  if trades <> expected then
    Printf.ksprintf failwith "hand calculation %s, model %s" (describe expected) (describe trades);
  if not model_only then begin
    let r, data = replay events in
    let day = finish r and log = Log.create () in
    compare_run ~seed:0 ~first:0 ~stop ~delay ~post_only data log model (fun s ->
        let got = run ~log day ~delay ~post_only s in
        assert (run day ~delay ~post_only s = got);
        got)
  end;
  result

let bid p n = p, n, no_ask, 0
let ask p n = no_bid, 0, p, n
let cancel = bid no_bid 0
let keep v = v.bid, v.bid_size, v.ask, v.ask_size
let at_times actions = Array.mapi (fun i a -> i, a) actions
let quiet = Add (Buy, -20, 1)

let ladder_cases () =
  let check actions bids fills =
    let events = at_times actions in
    let stop = Array.length events in
    let decide v = { bids = bids v; asks = []; limit = None } in
    let (_, trades, _) as model = run_ladder events ~first:0 ~stop ~post_only:false ~delay:0 decide in
    if trades <> fills then Printf.ksprintf failwith "expected %s, model %s" (describe fills) (describe trades);
    if not model_only then begin
      let r, data = replay events in
      let day = finish r and log = Log.create () in
      compare_run ~make:ladder_observer ~seed:0 ~first:0 ~stop ~delay:0 ~post_only:false data log model
        (run ~log day ~delay:0 ~post_only:false)
    end
  in
  (* The displaced buyer at 10 misses the remainder. We can take
     that lot, but still have to wait behind one at 9. *)
  check [| Add (Buy, 10, 2); Add (Sell, 10, 1); Add (Sell, 10, 2); Add (Sell, 9, 2) |]
    (fun v -> match v.event with
       | 0 -> [11, 1; 9, 2]
       | 2 -> [10, 1; 9, 2]
       | _ -> v.bids_at)
    [1, Buy, 11, 1, false; 2, Buy, 10, 1, true; 3, Buy, 9, 1, false];
  (* Nobody was waiting at 11 in the record. The two displaced at
     10 go in front of our new 9 even after the displayed bid cancels. *)
  check [| Add (Buy, 10, 3); Add (Sell, 10, 2); Cancel 0; Add (Sell, 9, 4) |]
    (fun v -> match v.event with 0 -> [11, 2] | 1 -> [9, 4] | _ -> v.bids_at)
    [1, Buy, 11, 2, false; 3, Buy, 9, 2, false];
  (* The first order at 10 moved from 9. It has priority over the
     top-up sent in the same step. A cut leaves just the moved order. *)
  check [| quiet; Add (Sell, 11, 1); quiet; Add (Sell, 10, 3) |]
    (fun v -> match v.event with
       | 0 -> [11, 1; 9, 2]
       | 1 -> [10, 2; 10, 2]
       | 2 -> [10, 2]
       | _ -> [])
    [1, Buy, 11, 1, false; 3, Buy, 10, 2, false];
  check [| quiet; Add (Sell, 9, 4) |]
    (fun v -> if v.event = 0 then [9, 3; 11, 2; 10, 1] else [])
    [1, Buy, 11, 2, false; 1, Buy, 10, 1, false; 1, Buy, 9, 1, false]

let invalid_ladders () =
  let day = finish (fst (replay [| 0, quiet |])) in
  List.iter (fun (bad : int) ->
      let s =
        let open Pure in
        ladder ~start:(fun () -> ()) (fun () _ quotes ->
            match bad with
            | 0 -> Quotes.limit quotes (-1)
            | 1 | 2 ->
                Quotes.bid quotes ~price:1 ~lots:max_int;
                Quotes.bid quotes ~price:bad ~lots:1
            | _ ->
                Quotes.limit quotes 0;
                Quotes.bid quotes ~price:8 ~lots:1;
                Quotes.ask quotes ~price:10 ~lots:1;
                Quotes.bid quotes ~price:bad ~lots:1)
      in
      Boundaries.invalid (fun () -> run day ~delay:0 ~post_only:false s)) [0; 1; 2; 10; 11]

let priority () =
  (* Four first, then a public five. Two trade, leaving two ahead of
     the public three. Add four behind them and cut that four to one.
     The next three sells get our two and one public lot. Four of
     the public five still wait, so only 5 - 4 reaches our last one. *)
  let events = at_times [| quiet; Add (Buy, 10, 5); Add (Sell, 10, 2); quiet;
                           Add (Sell, 10, 3); Add (Sell, 10, 5) |] in
  let r = case events (fun v ->
      match v.event with
      | 0 -> bid 10 4
      | 2 -> assert (v.bid_size = 2); bid 10 6
      | 3 -> bid 10 3
      | 4 -> assert (v.bid_size = 1); keep v
      | _ -> keep v)
      [2, Buy, 10, 2, false; 4, Buy, 10, 2, false; 5, Buy, 10, 1, false] in
  assert (r.sent = 3 && r.cash = -50);
  (* With no public order between the two bids, a sell of four fills
     the first two and only two of the three behind. One log entry. *)
  let r = case (at_times [| quiet; quiet; Add (Sell, 10, 4) |])
      (fun v -> match v.event with 0 -> bid 10 2 | 1 -> bid 10 5 | _ -> keep v)
      [2, Buy, 10, 4, false] in
  assert (r.trades = 1 && r.bought = 4);
  (* Move both orders, cutting the second from three to two. Both
     now follow the public three at 11. Only 5 - 3 = 2 can trade.
     Two new orders, two moves and one cancel for the remainder. *)
  let events = at_times [| quiet; Add (Buy, 11, 3); quiet; Add (Sell, 11, 5) |] in
  let r = case events (fun v ->
      match v.event with
      | 0 -> bid 10 2
      | 1 -> bid 10 5
      | 2 -> bid 11 4
      | _ -> cancel)
      [3, Buy, 11, 2, false] in
  assert (r.sent = 5 && r.bought = 2)

let taking () =
  (* Take 2 + 3 + 1. Leave the 14s alone. The two left wait at 13. *)
  let events = at_times [| Add (Sell, 10, 2); Add (Sell, 11, 3); Add (Sell, 12, 1);
                           Add (Sell, 14, 5); Add (Sell, 13, 2) |] in
  let r = case events (fun v -> if v.event = 3 then bid 13 8 else keep v)
      [3, Buy, 10, 2, true; 3, Buy, 11, 3, true; 3, Buy, 12, 1, true;
       4, Buy, 13, 2, false] in
  assert (r.cash = -91 && r.taken = 6 && r.closing = 8 * 13);
  (* Take four. A second four cannot trade. At two showing we have
     had two. When five show, only the three new ones are available. *)
  let r = case (at_times [| Add (Sell, 10, 4); quiet; Reduce (0, 2); Add (Sell, 10, 3) |])
      (fun v -> if v.event < 2 then bid 10 4 else if v.event = 2 then cancel else bid 10 5)
      [0, Buy, 10, 4, true; 3, Buy, 10, 3, true] in
  assert (r.bought = 7);
  (* The sell of five rests in the record. We already bought three
     passively at 10, so a new bid can take only two at 9. *)
  let r = case (at_times [| quiet; Add (Sell, 9, 5) |])
      (fun v -> bid 10 (if v.event = 0 then 3 else 5))
      [1, Buy, 10, 3, false; 1, Buy, 9, 2, true] in
  assert (r.taken = 2 && r.cash = -48);
  (* Selling three at -4 costs twelve. With no offers, closing
     falls back to -4. Traded value ignores the sign. *)
  let r = case [| 0, Add (Buy, -4, 3) |] (fun _ -> ask (-4) 3)
      [0, Sell, -4, 3, true] in
  assert (r.cash = -12 && r.closing = 12 && r.value = 12. && r.taken_value = 12.)

let gone () =
  (* Take three at 9. Reopening offers none of those three, and
     replacing them with five at 9 offers only 5 - 3 = 2. *)
  let r = case (at_times [| Add (Sell, 9, 3); Halt; Reopen; Replace (0, 9, 5) |])
      (fun v -> if v.event = 0 then bid 10 8 else keep v)
      [0, Buy, 9, 3, true; 3, Buy, 10, 2, false] in
  assert (r.bought = 5 && r.unclosed = 5);
  (* Of three bought passively, two came from 8 and one from 9.
     The next bid can take 3 - 1 at 9 and none at 8. *)
  let r = case (at_times [| quiet; Batch (Sell, [10, 1; 9, 3; 8, 2]) |])
      (fun v -> if v.event = 0 then bid 10 3 else bid 9 5)
      [1, Buy, 10, 3, false; 1, Buy, 9, 2, true] in
  assert (r.cash = -48)

let displaced () =
  let sell n = Add (Sell, 10, n) in
  (* Our two take the first two trades of a public five. Join again.
     Selling three clears the displayed three ahead of us, then a
     further three gets the two displaced lots and one of ours. *)
  let events = at_times [| quiet; Add (Buy, 10, 5); sell 2; sell 3; sell 3 |] in
  let r = case events (fun v -> if v.event = 0 || v.event = 2 then bid 10 2 else keep v)
      [2, Buy, 10, 2, false; 4, Buy, 10, 1, false] in
  assert (r.bought = 3);
  (* Move to 10 only after the price empties. Both can now trade. *)
  let r = case events (fun v -> match v.event with
      | 0 | 3 -> bid 10 2 | 2 -> bid 9 2 | _ -> keep v)
      [2, Buy, 10, 2, false; 4, Buy, 10, 2, false] in
  assert (r.bought = 4);
  (* Our first two, a public three, our next two. Four sells reach
     the first, just one reaches the second. The excess 2 - 1 waits
     ahead of both the second and a fresh top-up at the empty price. *)
  let events = at_times [| quiet; Add (Buy, 10, 3); sell 4; sell 1; sell 3 |] in
  let r = case events (fun v -> match v.event with
      | 0 -> bid 10 2 | 1 -> bid 10 4 | 2 -> bid 10 3 | _ -> keep v)
      [2, Buy, 10, 2, false; 4, Buy, 10, 3, false] in
  assert (r.bought = 5);
  (* The displaced buyer gets the sell at 9. We get the next at 10.
     Neither lot remains for a bid that could take both. *)
  let events = at_times [| quiet; Add (Buy, 10, 2); sell 1; Cancel 1; Add (Sell, 9, 1); sell 1 |] in
  let r = case events (fun v -> match v.event with
      | 0 | 2 -> bid 10 1 | 5 -> bid 10 2 | _ -> keep v)
      [2, Buy, 10, 1, false; 5, Buy, 10, 1, false] in
  assert (r.taken = 0);
  (* A misses the first sell. The price empties, but A still stands
     ahead of our second bid. A gets the next sell in place of B.
     Cancel C. The last two go to our second bid and B. *)
  let events = at_times [| quiet; Add (Buy, 10, 1); sell 1;
                           Add (Buy, 10, 1); Add (Buy, 10, 1); sell 1; Cancel 4; sell 2 |] in
  let r = case events (fun v -> match v.event with
      | 0 -> bid 10 1 | 1 | 5 -> bid 10 2 | _ -> keep v)
      [2, Buy, 10, 1, false; 7, Buy, 10, 1, false] in
  assert (r.bought = 2);
  (* A survives the empty price ahead of our second bid. B joins
     before we withdraw that bid. Rejoin, cancel B. The next sell
     goes to A, the one after to us. *)
  let events = at_times [| quiet; Add (Buy, 10, 1); sell 1; Add (Buy, 10, 1);
                           quiet; Cancel 3; sell 1; sell 1 |] in
  let r = case events (fun v -> match v.event with
      | 0 | 4 -> bid 10 1 | 1 -> bid 10 2 | 3 -> cancel | _ -> keep v)
      [2, Buy, 10, 1, false; 7, Buy, 10, 1, false] in
  assert (r.bought = 2);
  (* Withdraw before the price empties instead. Reuse the slot
     after B joins. Only B is ahead, so 2 - 1 = 1 reaches us. *)
  let events = at_times [| quiet; Add (Buy, 10, 2); sell 1; Cancel 1;
                           Add (Buy, 10, 1); sell 2 |] in
  let r = case events (fun v -> match v.event with
      | 0 | 4 -> bid 10 1 | 1 -> bid 10 2 | 2 -> cancel | _ -> keep v)
      [2, Buy, 10, 1, false; 5, Buy, 10, 1, false] in
  assert (r.bought = 2);
  (* Taking two public offers leaves nobody displaced. After they
     cancel, the very next buyer gets our offer. *)
  let r = case (at_times [| Add (Sell, 10, 2); quiet; Cancel 0; Add (Buy, 10, 1) |])
      (fun v -> if v.event = 0 then bid 10 2 else ask 10 1)
      [0, Buy, 10, 2, true; 3, Sell, 10, 1, false] in
  assert (r.sold = 1)

let extremes () =
  (* Short two with one bid. At min_int the deficit is min_int + 2 - 1.
     At max_int we could reuse the bid, but max_int + 2 must saturate.
     Reverse both sides to check the ask. *)
  List.iter (fun s ->
      let buy = s = Hindsight.Buy in
      let events = at_times [| Add (s, 0, 2); quiet; quiet |] in
      let r = case events (fun v ->
          if v.event = 2 then begin
            let more, less = if buy then v.can_buy, v.can_sell else v.can_sell, v.can_buy in
            assert (more = (min_int + 1, 2, 5, 22, max_int));
            assert (less = (min_int, -2, 1, 18, max_int - 2))
          end;
          match v.event with
          | 0 -> if buy then ask 0 2 else bid 0 2
          | 1 -> if buy then bid (-1) 1 else ask 1 1
          | _ -> keep v)
          [0, other s, 0, 2, true] in
      assert (r.taken = 2);
      (* Hold max_int at zero with max_int more working. Even at
         max_int we are max_int over. At zero that deficit saturates. *)
      let away = Add (s, (if buy then -1 else 1), 1) in
      let events = at_times [| Add (s, 0, max_int); away; away |] in
      let r = case events (fun v ->
          if v.event = 2 then begin
            let room = if buy then v.can_sell else v.can_buy in
            assert (room = (min_int, min_int, min_int, min_int, -max_int))
          end;
          if buy then ask 0 max_int else bid 0 max_int)
          [0, other s, 0, max_int, true] in
      assert (r.unclosed = max_int)) [Buy; Sell]

let flight () =
  (* The sale arrives at 3 and the purchase at 4, both after event 1. *)
  let events = [| 0, Add (Buy, 5, 1); 1, Add (Sell, 6, 1); 5, quiet |] in
  ignore (case ~delay:3 events (fun v ->
      match v.event with 0 -> ask 5 1 | 1 -> bid 6 1 | _ -> keep v)
      [1, Sell, 5, 1, true; 1, Buy, 6, 1, true] : Result.t);
  (* At time 2 the bid for two is still on its way. Its cancel is
     due at 3, just after the sell. Only one more is safe at limit 3. *)
  let events = at_times [| quiet; quiet; quiet; Add (Sell, 10, 2); quiet; Add (Sell, 10, 1) |] in
  let r = case ~delay:2 events (fun v ->
      match v.event with
      | 0 -> bid 10 2
      | 1 -> cancel
      | 2 -> assert (v.bid_size = 0 && v.can_buy = (min_int, -2, 1, 18, max_int - 2)); bid 10 1
      | 3 -> assert (v.bid_size = 1 && v.position = 2); keep v
      | _ -> keep v)
      [3, Buy, 10, 2, false; 5, Buy, 10, 1, false] in
  assert (r.bought = 3 && r.sent = 3);
  (* Move five to three at 11. Two trade at 10 just before the move.
     Of the three requested only one should arrive. *)
  let events = at_times [| quiet; quiet; Add (Sell, 10, 2); Add (Sell, 11, 5) |] in
  let r = case ~delay:1 events (fun v ->
      match v.event with
      | 0 -> bid 10 5
      | 1 -> bid 11 3
      | 2 -> assert (v.bid = 11 && v.bid_size = 1); keep v
      | _ -> keep v)
      [2, Buy, 10, 2, false; 3, Buy, 11, 1, false] in
  assert (r.sent = 2 && r.bought = 3);
  (* Two old lots trade before the top-up arrives. The extra three
     are a separate order and can all trade at the next event. *)
  let r = case ~delay:1 (at_times [| quiet; quiet; Add (Sell, 10, 2); Add (Sell, 10, 4) |])
      (fun v -> match v.event with 0 -> bid 10 2 | 1 -> bid 10 5 | _ -> keep v)
      [2, Buy, 10, 2, false; 3, Buy, 10, 3, false] in
  assert (r.bought = 5 && r.sent = 2);
  (* Reducing five to two has not freed three lots yet. At limit 20
     we can reuse two and add fifteen. All five can still trade, and
     a top-up of one is independent of the pending reduction. *)
  let events = at_times [| quiet; quiet; quiet; Add (Sell, 10, 5); quiet; Add (Sell, 10, 2) |] in
  let r = case ~delay:2 events (fun v ->
      match v.event with
      | 0 -> bid 10 5
      | 1 -> bid 10 2
      | 2 -> assert (v.can_buy = (min_int, -5, -2, 17, max_int - 3)); bid 10 3
      | 3 -> assert (v.bid_size = 1); keep v
      | _ -> keep v)
      [3, Buy, 10, 5, false; 5, Buy, 10, 1, false] in
  assert (r.bought = 6 && r.sent = 3)

let post () =
  (* Only two would cross but all five are refused. The move to 9
     was already in flight and has no order left to move. *)
  let events = at_times [| Add (Sell, 10, 2); quiet; quiet; Add (Sell, 9, 5) |] in
  let r = case ~post_only:true ~delay:1 events (fun v ->
      match v.event with
      | 0 -> bid 10 5
      | 1 -> bid 9 5
      | _ -> assert (v.bid = no_bid && v.bid_size = 0); keep v) [] in
  assert (r.refused = 1 && r.sent = 2);
  (* A top-up of three, unlike a move, is a new order. The offer
     disappears between the refused five and the arrival of the three. *)
  let events = at_times [| Add (Sell, 10, 2); quiet; quiet; Cancel 0; Add (Sell, 10, 5) |] in
  let r = case ~post_only:true ~delay:2 events (fun v ->
      match v.event with
      | 0 -> bid 10 5
      | 1 -> bid 10 8
      | 3 -> assert (v.bid_size = 3); keep v
      | _ -> keep v)
      [4, Buy, 10, 3, false] in
  assert (r.refused = 1 && r.sent = 2);
  (* A disabled side cannot cross the other, even at a better price. *)
  let r = case (at_times [| quiet; quiet; quiet |]) (fun v ->
      match v.event with
      | 0 -> 12, 0, 10, 3
      | 1 -> 12, 3, 10, -1
      | _ -> no_bid, 4, no_ask, 5) [] in
  assert (r.sent = 4)

let closing () =
  (* Buy seven at 12. Close two at 10, one at 9 and the missing
     four at 9 as well. Cash is -84, closing is 20 + 45. *)
  let events = at_times [| Add (Buy, 9, 1); Add (Buy, 10, 2); Add (Sell, 12, 7) |] in
  let r = case events (fun v -> if v.event = 2 then bid 12 7 else cancel)
      [2, Buy, 12, 7, true] in
  assert (r.closing = 65 && r.cash = -84 && r.unclosed = 4);
  (* Sell two at 10 and buy them back at 11 and 12. Both legs pay
     taker fees on their absolute value, including the negative closing. *)
  let events = at_times [| Add (Sell, 11, 1); Add (Sell, 12, 1); Add (Buy, 10, 2) |] in
  let r = case events (fun v -> if v.event = 2 then ask 10 2 else cancel)
      [2, Sell, 10, 2, true] in
  assert (r.cash = 20 && r.closing = -23 && r.unclosed = 0);
  if not model_only then
    assert (Result.profit r ~make:(Fee.per_lot 0.) ~take:(Fee.of_value 0.25) = -13.75);
  (* Make four at 10, take two at 9. The 9s are gone for this run,
     so closing sells one at 8 and guesses one at 8. Worth = -40 + 18 + 16 = -6. *)
  let events = at_times [| Add (Buy, 8, 1); Add (Buy, 9, 2); Add (Sell, 10, 4) |] in
  let r = case events (fun v ->
      match v.event with 1 -> bid 10 4 | 2 -> ask 9 2 | _ -> cancel)
      [2, Buy, 10, 4, false; 2, Sell, 9, 2, true] in
  assert (r.cash = -22 && r.closing = 16 && r.unclosed = 1 && r.value = 58. && r.taken_value = 18.);
  if not model_only then begin
    (* Rebate 4 * .25 and pay 4 * .50. Or get 40 * .01 and pay 34 * .02. *)
    assert (Result.profit r ~make:(Fee.per_lot (-0.25)) ~take:(Fee.per_lot 0.5) = -7.);
    let net = Result.profit r ~make:(Fee.of_value (-0.01)) ~take:(Fee.of_value 0.02) in
    assert (abs_float (net +. 6.28) < 1e-10)
  end

(* Use exactly the same stream of desired sizes on both sides of the
   comparison. Some quotes cancel a side altogether. *)
let limit_quote =
  let open Pure in
  fun state buy sell ->
    state := (!state * 1664525 + 1013904223) land max_int;
    let x = !state lsr 8 in
    let price = x mod 11 - 5 in
    let size mask room = if x land mask = 0 then 0 else Int.min room (1 + x mod 6) in
    price, size 64 buy, price + 1, size 128 sell

let limited (seed : int) count =
  let open Pure in
  strategy ~start:(fun () -> ref seed) (fun state p ->
      let open Past in
      let buy = if count then can_buy p ~limit:3 else 3 - position p in
      let sell = if count then can_sell p ~limit:3 else 3 + position p in
      let bid, bid_size, ask, ask_size = limit_quote state buy sell in
      #{ bid; bid_size; ask; ask_size })

(* The same stream through the two quote interfaces must agree even
   when a move arrives after a fill or a post-only refusal. *)
let one_level () =
  for seed = 1 to 100 do
    let day = finish (fst (replay (generate seed))) in
    let layers =
      let open Pure in
      ladder ~start:(fun () -> ref seed) (fun state p q ->
          let bid, x, ask, y = limit_quote state (Past.can_buy p ~limit:3) (Past.can_sell p ~limit:3) in
          Quotes.bid q ~price:bid ~lots:x;
          Quotes.ask q ~price:ask ~lots:y)
    in
    let play s =
      let log = Log.create () in
      let result = run day ~log ~delay:(seed mod 7) ~post_only:(seed mod 2 = 0) s in
      result, entries log
    in
    assert (play layers = play (limited seed true))
  done

let limits () =
  let over = ref 0 in
  for seed = 1 to 500 do
    let events = generate seed and delay = 1 + seed mod 6 in
    let day = if model_only then None else Some (finish (fst (replay events))) in
    let check count =
      let state = ref seed in
      let capped v =
        let _, _, buy, _, _ = v.can_buy and _, _, sell, _, _ = v.can_sell in
        let buy, sell = if count then buy, sell else 3 - v.position, 3 + v.position in
        limit_quote state buy sell
      in
      let stop = Array.length events in
      let result, trades, _ = Simulator.run events ~first:0 ~stop ~delay ~post_only:false capped in
      Option.iter (fun day ->
          let log = Log.create () in
          let got = run day ~log ~delay ~post_only:false (limited seed count) in
          assert (got = result && entries log = trades)) day;
      let held = ref 0 in
      List.iter (fun (_, side, _, lots, _) ->
          held := !held + (if side = Hindsight.Buy then lots else -lots);
          if abs !held > 3 then (assert (not count); incr over)) trades
    in
    check true;
    check false
  done;
  assert (!over > 0);
  if model_only then Printf.printf "Position alone exceeded the limit after %d fills.\n" !over

let allocation () =
  let h = Hindsight.create () in
  let r = Recorder.create h in
  for time = 0 to 99_999 do
    Boundaries.close h;
    Recorder.see r ~time ()
  done;
  let day = finish r and log = Log.create () in
  let s =
    let open Pure in
    strategy ~start:(fun () -> ()) (fun () p ->
        if Past.event p mod 2 = 0 then Boundaries.one 2 no_ask else Boundaries.one no_bid 1)
  in
  let measure () =
    let before = Gc.allocated_bytes () in
    let result = run day ~log ~delay:0 ~post_only:false s in
    let words = (Gc.allocated_bytes () -. before) /. float (Sys.word_size / 8) in
    assert (result.taken = 100_000 && Log.length log = 100_000);
    words
  in
  ignore (measure ());
  let words = measure () in
  if words > 256. then Printf.ksprintf failwith "Blind.run allocated %.0f words" words

let () =
  if not model_only then one_level ();
  ladder_cases ();
  priority ();
  taking ();
  gone ();
  displaced ();
  extremes ();
  flight ();
  post ();
  closing ();
  limits ();
  cuts ();
  let coverage = [waited; between; blocked; short; held_up; several; better_ahead;
                  top_to_bottom; Simulator.limited; some_rest; tightened; too_dear] in
  windfalls := 0;
  List.iter (fun n -> n := 0) coverage;
  for seed = 1 to 500 do
    let events = generate seed in
    properties seed events (fst events.(Array.length events / 2))
  done;
  (* Long enough for any error in the counts to build up. *)
  for seed = 501 to 504 do
    let events = generate ~length:2_000 seed in
    properties seed events (fst events.(1_000))
  done;
  Printf.printf "%d orders joined behind displaced lots, %d displacements between orders, \
                 %d fills blocked by gone lots, %d runs unclosed\n%!" !waited !between !blocked !short;
  Printf.printf "%d held up, %d reached several prices, %d behind better prices, %d top to bottom, \
                 %d limited, %d limits tightened, %d rests reached some prices, %d too dear for somebody, %d immediate windfalls\n%!"
    !held_up !several !better_ahead !top_to_bottom !Simulator.limited !tightened !some_rest !too_dear !windfalls;
  List.iter (fun n -> assert (!n > 0)) coverage;
  if model_only then print_endline "Blind model passed hand cases, 500 short days and 4 long ones."
  else (Boundaries.check (); invalid_ladders (); allocation ())
