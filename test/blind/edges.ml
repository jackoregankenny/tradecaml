(* Cases small enough to work out by hand. *)
open Blind
open Hindsight

(* Events a time unit apart: what each reports, then the best prices. *)
let day events =
  let h = Hindsight.create () in
  let r = Recorder.create h in
  List.iteri (fun time (reports, bid, ask) ->
      ignore (begin_event h : int);
      List.iter (fun report -> report h) reports;
      touch h ~bid ~ask;
      Recorder.see r ~time ()) events;
  finish r

let show side price by h = resized h ~side ~price ~by
let rest side price lots h = rested h ~side ~price ~lots
let trade side price ~born lots h = executed h ~side ~price ~born ~lots; resized h ~side ~price ~by:(-lots)
let join side price lots h = rest side price lots h; show side price lots h
let quiet bid ask = [], bid, ask

(* Follow a list of bids, or keep the last. *)
let play ?(delay = 0) day (bids : (int * int) list) =
  let log = Log.create () in
  let follow =
    let open Pure in
    strategy ~start:(fun () -> ref bids) (fun bids p ->
        let bid, bid_size =
          match !bids with
          | [] -> Past.bid p, Past.bid_size p
          | x :: rest -> bids := rest; x
        in
        #{ bid; bid_size; ask = no_ask; ask_size = 0 })
  in
  let result = run ~log day ~delay ~post_only:false follow in
  result, List.init (Log.length log) (fun i -> Log.(event log i, price log i, lots log i, taken log i))

(* A side with a reserved price is inactive. *)
let () =
  let day = day [ quiet no_bid no_ask ] in
  let inactive =
    strategy ~start:(fun () -> ()) (fun () _ -> #{ bid = no_ask; bid_size = 1; ask = no_bid; ask_size = 1 })
  in
  assert ((run day ~delay:0 ~post_only:false inactive).sent = 0)

(* The old order can still trade when the new one is sent. Neither overflows
   alone, and no money has changed hands. *)
let () =
  let day = day [ quiet no_bid no_ask; quiet no_bid no_ask; quiet no_bid no_ask ] in
  let bids = [ 0, max_int; 0, 0; 0, 1 ] in
  assert ((fst (play day bids)).sent = 3);
  match play ~delay:2 day bids with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "Blind: outstanding lots overflowed"

(* The bid sent at event 0 takes one lot just after 1. Its move to 3 arrives
   after 2, by which time the slot holds a new bid for 1. *)
let () =
  let day = day [ [ show Sell 2 2 ], no_bid, 2; quiet no_bid 2; quiet no_bid 2 ] in
  let result, _ = play ~delay:1 day [ 2, 1; 3, 1; 1, 1 ] in
  assert (result.sent = 3 && result.taken = 1 && result.cash = -2)

(* With no limit there is always room: flat, short, or with a bid working. *)
let () =
  let day = day [ [ show Buy 1 5 ], 1, no_ask; quiet 1 no_ask; quiet 1 no_ask ] in
  let seller =
    let open Pure in
    strategy ~start:(fun () -> ()) (fun () p ->
        let buy = Past.can_buy p ~limit:max_int and sell = Past.can_sell p ~limit:max_int in
        if buy <> max_int || sell <> max_int + Past.position p then failwith "no limit";
        #{ bid = 0; bid_size = 7; ask = 1; ask_size = (if Past.event p = 0 then 2 else 0) })
  in
  assert (Result.position (run day ~delay:0 ~post_only:false seller) = -2)

(* Long one, with [max_int] more on the way: one too many. *)
let () =
  let day = day [ [ show Sell 0 1 ], no_bid, 0; quiet no_bid 0; quiet no_bid 0 ] in
  let buyer =
    let open Pure in
    strategy ~start:(fun () -> ()) (fun () p ->
        if Past.event p = 2 && Past.can_buy p ~limit:max_int <> -1 then failwith "one too many";
        #{ bid = 0; bid_size = (if Past.event p = 0 then 1 else max_int); ask = no_ask; ask_size = 0 })
  in
  assert ((run day ~delay:0 ~post_only:false buyer).bought = 1)

(* One lot is offered at 10 and the bid for two takes it. A halt hides the
   book, and on reopening every level is reported again. That lot is gone. *)
let () =
  let halt = quiet no_bid no_ask and reopening = [ rest Sell 10 1 ], no_bid, 10 in
  let start = [ show Sell 10 1 ], no_bid, 10 in
  let result, trades = play (day [ start; halt; reopening ]) [ 10, 2 ] in
  assert (trades = [ 0, 10, 1, true ] && result.sent = 1);
  (* If four more joined during the halt, the bid gets its second lot. *)
  let halt = [ show Sell 10 4 ], no_bid, no_ask and reopening = [ rest Sell 10 5 ], no_bid, 10 in
  let _, trades = play (day [ start; halt; reopening ]) [ 10, 2 ] in
  assert (trades = [ 0, 10, 1, true; 2, 10, 1, false ])

(* A bid for one at 10 trades with whatever comes to rest at 9 first, in
   whichever order the two levels are reported. So the 9 is gone. *)
let () =
  let both = [ join Sell 9 1; join Sell 10 1 ] in
  List.iter (fun reports ->
      let _, trades = play (day [ quiet no_bid no_ask; reports, no_bid, 9 ]) [ 10, 1; 9, 1 ] in
      assert (trades = [ 1, 10, 1, false ])) [ both; List.rev both ]

(* Ours, somebody's, then ours again, one lot each. The first sell trades with
   us, so the next goes to the other bid and only the third to our second. *)
let () =
  let sell born = [ trade Buy 10 ~born 1 ], 10, no_ask in
  let start = [ quiet no_bid no_ask; [ show Buy 10 1 ], 10, no_ask; [ show Buy 10 5 ], 10, no_ask ] in
  let _, trades = play (day (start @ [ sell 1; sell 2; sell 2 ])) [ 10, 1; 10, 2 ] in
  assert (trades = [ 3, 10, 1, false; 5, 10, 1, false ])

(* Two of ours trade ahead of somebody's nine. Ask for two more and those two
   are still waiting, so of the next three lots to reach us we get one. *)
let () =
  let shown by = [ show Buy 10 by ], 10, no_ask and sell born lots = [ trade Buy 10 ~born lots ], 10, no_ask in
  let start = [ quiet no_bid no_ask; shown 9; sell 1 2 ] in
  let _, trades = play (day (start @ [ shown 8; shown (-7); sell 3 3 ])) [ 10, 2; 10, 2; 10, 2 ] in
  assert (trades = [ 2, 10, 2, false; 5, 10, 1, false ]);
  (* Had the price emptied before we asked, nobody would be. *)
  let empty = [ show Buy 10 (-7) ], no_bid, no_ask in
  let _, trades = play (day (start @ [ empty; shown 8; sell 4 3 ])) [ 10, 2; 10, 2; no_bid, 0; 10, 2 ] in
  assert (trades = [ 2, 10, 2, false; 5, 10, 2, false ])

(* Ours, somebody's, ours. The first sell trades with us and leaves the price
   showing nothing. Our second still waits for the other bid, so our third,
   though sent to an empty price, waits for both. *)
let () =
  let start = [ quiet no_bid no_ask; [ show Buy 10 1 ], 10, no_ask; [ trade Buy 10 ~born:1 1 ], no_bid, no_ask ] in
  let more = [ show Buy 9 9 ], 9, no_ask and sell = [ trade Buy 9 ~born:3 1 ], 9, no_ask in
  let _, trades = play (day (start @ [ more; sell; sell; sell ])) [ 10, 1; 10, 2; 10, 2 ] in
  assert (trades = [ 2, 10, 1, false; 5, 10, 1, false; 6, 10, 1, false ])

(* Ours, A, ours. The first sell trades with us and shows an empty price. Two
   of B's join. The next sell is A's here and one of B's in the record, so when
   B cancels what is showing, one more still waits: behind our second, ahead of
   our third. The last two sells are our second and that one. *)
let () =
  let shown by = [ show Buy 10 by ], 10, no_ask in
  let start = [ quiet no_bid no_ask; shown 1; [ trade Buy 10 ~born:1 1 ], no_bid, no_ask; shown 2;
                [ trade Buy 10 ~born:3 1 ], 10, no_ask; [ show Buy 10 (-1) ], no_bid, no_ask;
                [ show Buy 9 5 ], 9, no_ask; [ trade Buy 9 ~born:6 2 ], 9, no_ask ] in
  let _, trades = play (day start) [ 10, 1; 10, 2; 10, 1; 10, 1; 10, 2 ] in
  assert (trades = [ 2, 10, 1, false; 7, 10, 1, false ])

(* Ours, A, ours again. A still waits when the price shows nothing, as our
   second is behind them. B joins and our second withdraws. We come back, B
   leaves, and the next sell is A's. *)
let () =
  let shown by = [ show Buy 10 by ], 10, no_ask in
  let start = [ quiet no_bid no_ask; shown 1; [ trade Buy 10 ~born:1 1 ], no_bid, no_ask; shown 1; quiet 10 no_ask;
                [ show Buy 10 (-1); show Buy 9 5 ], 9, no_ask ] in
  let sell = [ trade Buy 9 ~born:5 1 ], 9, no_ask in
  let bids = [ 10, 1; 10, 2; 10, 1; no_bid, 0; 10, 1 ] in
  let _, trades = play (day (start @ [ sell ])) bids in
  assert (trades = [ 2, 10, 1, false ]);
  let _, trades = play (day (start @ [ sell; sell ])) bids in
  assert (trades = [ 2, 10, 1, false; 7, 10, 1, false ])

(* Our second leaves while A waits ahead of it, and then the price empties. So
   when our third arrives behind B, in the second's old slot, only B is ahead. *)
let () =
  let shown by = [ show Buy 10 by ], 10, no_ask and sell born = [ trade Buy 10 ~born 1 ], 10, no_ask in
  let day = day [ quiet no_bid no_ask; shown 3; sell 1; quiet 10 no_ask; [ show Buy 10 (-2) ], no_bid, no_ask;
                  shown 1; shown 2; sell 5; sell 6 ] in
  let _, trades = play day [ 10, 1; 10, 2; 10, 1; no_bid, 0; no_bid, 0; 10, 1 ] in
  assert (trades = [ 2, 10, 1, false; 8, 10, 1, false ])

(* We trade ahead of somebody at 10 and join again behind them. They cancel
   nothing we can see, so the sell that comes to rest at 9 was theirs and is
   gone. The next at 10 is ours. Then neither can be taken. *)
let () =
  let start =
    [ quiet no_bid no_ask; [ show Buy 10 2 ], 10, no_ask; [ trade Buy 10 ~born:1 1 ], 10, no_ask;
      [ show Buy 10 (-1) ], no_bid, no_ask; [ join Sell 9 1 ], no_bid, 9; [ join Sell 10 1 ], no_bid, 9 ] in
  let bids = [ 10, 1; 10, 1; 10, 1; 10, 1; 10, 1; 10, 5 ] in
  let _, trades = play (day start) bids in
  assert (trades = [ 2, 10, 1, false; 5, 10, 1, false ])

(* Short one with a bid for one working, the most we can hold is none. *)
let () =
  let day = day [ [ show Buy 1 1 ], 1, no_ask; quiet 1 no_ask; quiet 1 no_ask ] in
  let seller =
    let open Pure in
    strategy ~start:(fun () -> ()) (fun () p ->
        let first = Past.event p = 0 in
        if Past.event p = 2 && Past.can_buy p ~limit:min_int <> min_int then failwith "nothing to spare";
        #{ bid = 0; bid_size = (if first then 0 else 1); ask = 1; ask_size = (if first then 1 else 0) })
  in
  assert (Result.position (run day ~delay:0 ~post_only:false seller) = -1)

(* One buyer at 100 is no market for a hundred lots. *)
let () =
  let day = day [ [ show Sell 10 100 ], no_bid, 10; [ show Sell 10 (-100); show Buy 100 1 ], 100, no_ask ] in
  let result, _ = play day [ 10, 100; no_bid, 0 ] in
  assert (result.cash = -1000 && result.closing = 10_000 && result.unclosed = 99)
