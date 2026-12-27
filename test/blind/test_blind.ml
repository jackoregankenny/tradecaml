open Market
open Simulator
open Blind

let decide =
  let open Pure in
  fun state v ->
    let x = (!state * 1664525 + 1013904223 + v.event + v.time + v.position * 37
             + v.cash * 17 + v.bid + v.ask + v.seen.bid + v.seen.ask) land max_int in
    state := x;
    let p = (x lsr 8) mod 11 - 5 in
    match x mod 16 with
    | 0 | 1 | 2 -> #(v.bid, v.ask)
    | 3 | 4 -> #(no_bid, no_ask)
    | 5 -> #(no_bid, v.ask)
    | 6 -> #(v.bid, no_ask)
    | 7 -> #(v.seen.bid, v.seen.ask)
    | 8 | 9 -> #(6, no_ask)
    | 10 | 11 -> #(no_bid, -6)
    | _ -> #(p, p + 1)

exception Difference of view * view

(* [Pure] leaves out structural equality. These records are plain data. *)
external same : ('a : immutable_data). 'a -> 'a -> bool @@ stateless = "%equal"

let observer (seed : int) (expected : view list) (prefix : seen list) =
  let open Pure in
  Blind.strategy ~start:(fun () -> ref seed, ref expected, ref prefix) (fun (state, rest, history) p ->
      let open Past in
      let v = { event = event p; time = time p; seen = seen p; position = position p;
                cash = cash p; bid = bid p; ask = ask p;
                buying = buying p; selling = selling p } in
      (match !rest with
       | [] -> failwith "extra step"
       | want :: tail ->
           if not (same v want) then raise (Difference (want, v));
           rest := tail);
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
      decide state v)

let entries = Boundaries.contents

let show v =
  Printf.sprintf "event %d time %d position %d cash %d bid %d ask %d buying %d selling %d"
    v.event v.time v.position v.cash v.bid v.ask v.buying v.selling

let summary (r : Result.t) =
  Printf.sprintf "bought %d sold %d taken %d refused %d sent %d cash %d mark %d"
    r.bought r.sold r.taken r.refused r.sent r.cash r.mark

let describe trades =
  String.concat " " (List.map (fun (e, side, p, taken) ->
      Printf.sprintf "%d/%s/%d/%b" e (if side = Hindsight.Buy then "B" else "S") p taken) trades)

let expect seed events data ~first ~stop ~delay ~post_only log =
  let want, trades, views =
    Simulator.run events data ~first ~stop ~delay ~post_only (decide (ref seed))
  in
  let prefix = List.init first (fun i -> data.(first - i - 1)) in
  let verify got =
    let fail a b =
      Printf.ksprintf failwith "seed %d [%d,%d) delay %d post_only %b: expected %s, got %s"
        seed first stop delay post_only a b
    in
    if got <> want then fail (summary want) (summary got);
    let pos = want.bought - want.sold in
    assert (Result.position got = pos && Result.worth got = want.cash + pos * want.mark);
    if entries log <> trades then fail (describe trades) (describe (entries log))
  in
  observer seed views prefix, verify

let whole seed events =
  let r, data = replay events in
  let day = finish r and log = Log.create () and stop = Array.length events in
  assert (Day.length day = stop);
  List.iter (fun delay ->
      List.iter (fun post_only ->
          let s, verify = expect seed events data ~first:0 ~stop ~delay ~post_only log in
          verify (run ~log day ~delay ~post_only s)) [true; false])
    [0; 1; seed mod 9; max_int]

let parts seed events from =
  let r, data = replay events in
  let #(day, sealed) = split r ~from in
  let cut = Array.fold_left (fun i (time, _) -> if time < from then i + 1 else i) 0 events in
  assert (Day.length day = cut);
  let delay = seed mod 5 and post_only = seed mod 2 = 0 and log = Log.create () in
  let part = expect seed events data ~delay ~post_only in
  let s, verify = part ~first:0 ~stop:cut log in
  verify (run ~log day ~delay ~post_only s);
  let s, verify = part ~first:cut ~stop:(Array.length events) log in
  verify (test ~log sealed ~delay ~post_only s)

let properties seed events =
  try
    whole seed events;
    parts seed events (fst events.(Array.length events / 2))
  with Difference (a, b) ->
    Printf.ksprintf failwith "seed %d: expected %s, got %s" seed (show a) (show b)

let cuts () =
  let add = Add (Sell, 1, 1) in
  List.iter (fun events ->
      whole 7 events;
      List.iter (parts 7 events) [min_int; 0; max_int])
    [[||]; [| 0, add |]; [| min_int, add; 0, add; 0, add; max_int, add |]]

(* The sale arrives at 3 and the purchase at 4, both after event 1. *)
let arrival_order () =
  let r, _ = replay [| 0, Add (Buy, 5, 1); 1, Add (Sell, 6, 1); 5, Add (Buy, 1, 1) |] in
  let s =
    let open Pure in
    Blind.strategy ~start:(fun () -> ()) (fun () p ->
        match Past.event p with 0 -> #(no_bid, 5) | 1 -> #(6, no_ask) | _ -> #(Past.bid p, Past.ask p))
  in
  let log = Log.create () in
  let day = finish r in
  let result = run ~log day ~delay:3 ~post_only:false s in
  assert (run day ~delay:3 ~post_only:false s = result);
  assert (entries log = [1, Hindsight.Sell, 5, true; 1, Hindsight.Buy, 6, true])

(* Going by the position alone, an order whose cancel is still on its way can
   trade as well as the next one. Counting it holds the limit. *)
let limits () =
  let quoter ~limit ~count (seed : int) =
    let open Pure in
    strategy ~start:(fun () -> ref seed) (fun state p ->
        let open Past in
        let held = position p in
        if count && (held > limit || held < -limit) then failwith "over the limit";
        state := (!state * 1664525 + 1013904223) land max_int;
        let x = !state lsr 8 in
        let q = x mod 9 - 4 in
        let room held live quoting =
          if count then held + live + (if quoting then 0 else 1) <= limit else held < limit
        in
        #((if x land 64 = 0 && room held (buying p) (bid p <> no_bid) then q else no_bid),
          if x land 128 = 0 && room (-held) (selling p) (ask p <> no_ask) then q + 1 else no_ask))
  in
  let over = ref 0 and log = Log.create () in
  for seed = 1 to 500 do
    let r, _ = replay (generate seed) in
    let day = finish r and limit = 1 + (seed mod 3) and delay = seed mod 7 in
    let run count = run ~log day ~delay ~post_only:false (quoter ~limit ~count seed) in
    assert (abs (Result.position (run true)) <= limit);
    ignore (run false : Result.t);
    let held = ref 0 in
    for i = 0 to Log.length log - 1 do
      held := !held + (match Log.side log i with Buy -> 1 | Sell -> -1);
      if abs !held > limit then incr over
    done
  done;
  assert (!over > 0)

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
        if Past.event p mod 2 = 0 then #(2, no_ask) else #(no_bid, 1))
  in
  let measure () =
    let before = Gc.allocated_bytes () in
    let result = run day ~log ~delay:0 ~post_only:false s in
    let words = (Gc.allocated_bytes () -. before) /. float (Sys.word_size / 8) in
    assert (result.taken = 100_000 && Log.length log = 100_000);
    words
  in
  ignore (measure ());  (* grows the log *)
  let words = measure () in
  if words > 256. then Printf.ksprintf failwith "Blind.run allocated %.0f words" words

let () =
  Boundaries.check ();
  arrival_order ();
  limits ();
  cuts ();
  for seed = 1 to 500 do properties seed (generate seed) done;
  allocation ()
