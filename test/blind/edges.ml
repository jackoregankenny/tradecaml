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

let layers ?(delay = 0) events step =
  let log = Log.create () in
  let result = run ~log (day events) ~delay ~post_only:false (ladder ~start:(fun () -> ()) step) in
  result, List.init (Log.length log) (fun i -> Log.(event log i, price log i, lots log i, taken log i))

(* Bid once. Repeating the original sizes would top up after every fill. *)
let pair =
  let open Pure in
  fun () p (q @ local) ->
    let lots price = if Past.event p = 0 then 2 else Past.bid_at p ~price in
    Quotes.bid q ~price:99 ~lots:(lots 99);
    Quotes.bid q ~price:100 ~lots:(lots 100)

(* The sell of four reaches both prices. Reporting each execution on
   its own must not give us another lot at 99. *)
let () =
  let start = [ quiet no_bid no_ask; [ show Buy 100 1; show Buy 99 3 ], 100, no_ask ] in
  let a = trade Buy 100 ~born:1 1 and b = trade Buy 99 ~born:1 3 in
  let _, together = layers (start @ [ [ a; b ], no_bid, no_ask ]) pair in
  let _, apart = layers (start @ [ [ a ], 99, no_ask; [ b ], no_bid, no_ask ]) pair in
  assert (together = [ 2, 100, 2, false; 2, 99, 1, false ]);
  assert (apart = [ 2, 100, 1, false; 3, 100, 1, false; 3, 99, 1, false ])

(* The offer at 100 displaced nobody. Making the 99s wait for two lots
   would cost them the whole of the next offer. *)
let () =
  let _, trades = layers [ quiet no_bid no_ask; [ join Sell 100 2 ], no_bid, 100;
                           [ join Sell 99 2 ], no_bid, 99 ] pair in
  assert (trades = [ 1, 100, 2, false; 2, 99, 2, false ])

(* The allotment misses the best bid. Scheduling only that bid loses it. *)
let () =
  let auction h = crossed h ~price:99 in
  let allot h = allotted h ~side:Buy ~price:99 ~born:2 ~lots:1 in
  let _, trades = layers [ [ auction ], no_bid, no_ask; quiet no_bid no_ask;
                           [ show Buy 99 1 ], 99, no_ask; [ allot; show Buy 99 (-1) ], no_bid, no_ask ] pair in
  assert (trades = [ 3, 99, 1, false ])

(* Only the 100 moves, to 97. Replacing the order at 99 would put it
   behind the maker born at event 1. *)
let () =
  let step =
    let open Pure in
    fun () p (q @ local) ->
      let top = if Past.event p = 0 then 100 else 99 in
      for price = top - 2 to top do
        if Past.event p < 2 || price <> 99 then Quotes.bid q ~price ~lots:1
      done
  in
  let r, trades = layers [ quiet no_bid no_ask; [ show Buy 99 1 ], 99, no_ask;
                           [ trade Buy 99 ~born:1 1 ], no_bid, no_ask ] step in
  assert (r.sent = 4 && trades = [ 2, 99, 1, false ])

(* Our 10 trades a lot that was for somebody at 9. An offer at 9 and one at 10
   then come to rest together. The first goes to our other 10, and the second
   is too dear for the buyer at 9, who still gets the next offer there. It
   must not matter that they came together, and the 10 is still for sale. *)
let () =
  let step again =
    let open Pure in
    fun () p (q @ local) ->
      let keep price lots = Quotes.bid q ~price ~lots:(if Past.event p = 0 then lots else Past.bid_at p ~price) in
      keep 10 2;
      keep 9 1;
      if again && Past.event p = 3 then Quotes.bid q ~price:10 ~lots:1
  in
  let start = [ [ show Buy 9 2 ], 9, no_ask; [ trade Buy 9 ~born:0 1 ], 9, no_ask;
                [ show Buy 9 (-1) ], no_bid, no_ask ] in
  let nine = [ join Sell 9 1 ], no_bid, 9 and ten = [ join Sell 10 1 ], no_bid, 9 in
  let both = [ join Sell 9 1; join Sell 10 1 ], no_bid, 9 in
  let expected = [ 1, 10, 1, false; 3, 10, 1, false ] in
  assert (snd (layers (start @ [ both; nine ]) (step false)) = expected);
  assert (snd (layers (start @ [ nine; ten; nine ]) (step false)) = expected);
  assert (snd (layers (start @ [ both ]) (step true)) = expected @ [ 3, 10, 1, true ])

(* A limit that comes down cancels what no longer fits, whether the bid moves
   or stays. At first the 9 goes, then two lots of the 10. *)
let () =
  let none = [ quiet no_bid no_ask; quiet no_bid no_ask ] in
  let lower after price =
    let open Pure in
    fun () p (q @ local) ->
      let first = Past.event p = 0 in
      Quotes.limit q (if first then 5 else after);
      Quotes.bid q ~price:(if first then 9 else price) ~lots:5
  in
  let offer = [ join Sell 9 5 ], no_bid, 9 in
  let bought after price = (fst (layers (none @ [ offer ]) (lower after price))).bought in
  assert (bought 0 9 = 0 && bought 0 10 = 0 && bought 3 9 = 3 && bought 3 10 = 3);
  let shown = [ [ show Sell 10 5 ], no_bid, 10; quiet no_bid 10; quiet no_bid 10 ] in
  let taken after = (fst (layers shown (lower after 10))).taken in
  assert (taken 0 = 0 && taken 3 = 3);
  let step =
    let open Pure in
    fun () p (q @ local) ->
      let i = Past.event p in
      if i > 0 && Past.bid_at p ~price:10 <> 5 - (if i > 2 then 2 else 0) then failwith "limit";
      if i > 1 && Past.bid_at p ~price:9 <> 0 then failwith "worst first";
      Quotes.limit q (if i = 0 then 10 else if i = 1 then 5 else 3);
      Quotes.bid q ~price:10 ~lots:5;
      Quotes.bid q ~price:9 ~lots:5
  in
  assert ((fst (layers (List.init 5 (fun _ -> quiet no_bid no_ask)) step)).sent = 4)

(* The largest limit is still a limit. *)
let () =
  let events = [ [ show Sell 0 1 ], no_bid, 0; [ show Sell 0 (-1) ], no_bid, no_ask;
                 [ join Sell 0 max_int ], no_bid, 0 ] in
  let step =
    let open Pure in
    fun () p (q @ local) ->
      Quotes.limit q max_int;
      Quotes.bid q ~price:0 ~lots:(if Past.event p = 0 then 1 else max_int)
  in
  assert ((fst (layers events step)).bought = max_int)

(* One lot can find thousands of offers. *)
let () =
  let deep = List.init 20_000 (fun price -> join Sell price 1) in
  let step = let open Pure in fun () p (q @ local) -> if Past.event p = 0 then Quotes.bid q ~price:20_000 ~lots:1 in
  assert ((fst (layers [ quiet no_bid no_ask; deep, no_bid, 0 ] step)).bought = 1)

(* The limit leaves one price five short. Cutting the ten that move to fit it
   would split them, and then the halves, for as long as the market moves. *)
let () =
  let step =
    let open Pure in
    fun () p (q @ local) ->
      let i = Past.event p land 3 in
      let top = 100 + (if i = 3 then 1 else i) in
      Quotes.limit q 25;
      for price = top - 2 to top do Quotes.bid q ~price ~lots:10 done
  in
  let r, _ = layers (List.init 400 (fun _ -> quiet no_bid no_ask)) step in
  assert (r.sent = 3 + 399)

(* The old bids can all trade before their reductions arrive. No part of
   a reduction or a cancel can fund another order in the meantime. *)
let () =
  let step =
    let open Pure in
    fun () p (q @ local) ->
      if abs (Past.position p) > 5 then failwith "over the limit";
      Quotes.limit q 5;
      if Past.event p = 1 then begin
        if Past.bid_size p <> 5 || Past.bid p <> 10 || Past.bid_at p ~price:9 <> 1 then failwith "limit";
        Quotes.bid q ~price:10 ~lots:1
      end else begin
        let price = 10 + Past.event p mod 3 in
        Quotes.bid q ~price:(price - 1) ~lots:4;
        Quotes.bid q ~price ~lots:2;
        Quotes.bid q ~price ~lots:2
      end
  in
  let quiets n = List.init n (fun _ -> quiet no_bid no_ask) in
  let events = quiets 21 @ [ [ join Sell 8 100 ], no_bid, 8 ] @ List.init 25 (fun _ -> quiet no_bid 8) in
  let r, _ = layers ~delay:20 events step in
  assert (r.bought = 5 && r.taken = 0)

(* At either extreme the room on the closing side can exceed max_int.
   Zero still lets us close, but not go through flat. *)
let () =
  List.iter (fun (side : Hindsight.side) ->
      let step =
        let open Pure in
        fun () p (q @ local) ->
          let long = side = Sell in
          let close (q @ local) lots = if long then Quotes.ask q ~price:0 ~lots else Quotes.bid q ~price:0 ~lots in
          match Past.event p with
          | 0 ->
              Quotes.limit q max_int;
              if long then Quotes.bid q ~price:0 ~lots:max_int else Quotes.ask q ~price:0 ~lots:max_int
          | 1 -> Quotes.limit q (max_int - 1); close q max_int
          | 2 ->
              let left = if long then Past.ask_at p ~price:0 else Past.bid_at p ~price:0 in
              if left <> max_int then failwith "room overflowed";
              Quotes.limit q 0;
              close q max_int
          | _ ->
              Quotes.limit q 0;
              close q 2
      in
      let start = [ show side 0 max_int ], (if side = Buy then 0 else no_bid), (if side = Sell then 0 else no_ask) in
      let r, _ = layers [ start; [ show side 0 (-max_int) ], no_bid, no_ask; quiet no_bid no_ask;
                          [ join (if side = Buy then Sell else Buy) 0 max_int ], (if side = Sell then 0 else no_bid),
                          (if side = Buy then 0 else no_ask) ] step in
      assert (r.sent = 2 && Result.position r = 0)) [ Buy; Sell ]

(* A rest is nobody's trade. An auction trades as far as its price on both
   sides, and a maker born at event zero counts as much as a late allotment. *)
let () =
  let h = Hindsight.create () in
  let event () = ignore (begin_event h : int) in
  let close () = touch h ~bid:no_bid ~ask:no_ask in
  let worst event side = worst_traded h ~event ~side in
  event ();
  rested h ~side:Sell ~price:2 ~lots:1;
  close ();
  assert (worst 0 Buy = no_bid && worst 0 Sell = no_ask);
  event ();
  executed h ~side:Buy ~price:8 ~born:0 ~lots:max_int;
  executed h ~side:Buy ~price:10 ~born:0 ~lots:1;
  allotted h ~side:Sell ~price:12 ~born:0 ~lots:1;
  executed h ~side:Sell ~price:11 ~born:0 ~lots:1;
  close ();
  assert (worst 1 Buy = 8 && worst 1 Sell = 12);
  event ();
  crossed h ~price:3;
  executed h ~side:Buy ~price:5 ~born:0 ~lots:1;
  close ();
  assert (worst 2 Buy = 3 && worst 2 Sell = 3)

(* Our 11 trades two lots that were for somebody at 10, and our next bid at 10
   waits for them. One trades at 9 instead, so one still waits ahead of us.
   When we leave they must not be counted at 10 as well as at 9, or a new bid
   at 9 would wait for three. *)
let () =
  let day = day [ [ show Buy 10 5; show Buy 9 9 ], 10, no_ask; [ trade Buy 10 ~born:1 2 ], 10, no_ask;
                  [ show Buy 10 (-3); trade Buy 9 ~born:2 1 ], 9, no_ask; [ show Buy 10 1 ], 10, no_ask;
                  quiet 10 no_ask; [ show Buy 10 (-1); trade Buy 9 ~born:5 3 ], 9, no_ask ] in
  let _, trades = play day [ 11, 2; 10, 1; 10, 1; 9, 1 ] in
  assert (trades = [ 1, 11, 2, false; 5, 9, 1, false ])

(* An auction clears at 10 with our bid at 11, so somebody at 10 went without.
   They are ahead of our next bid there. *)
let () =
  let auction h = crossed h ~price:10 in
  let bids = [ 11, 2; 10, 1 ] in
  let day sale = day [ [ show Buy 10 9 ], 10, no_ask; [ auction ], 10, no_ask;
                       [ trade Buy 10 ~born:2 sale ], 10, no_ask ] in
  let lots sale = (fst (play (day sale) bids)).bought in
  assert (lots 2 = 2 && lots 3 = 3)

(* A zero limit must not hide a crossed ladder. Overflow is across all
   prices on a side, even if not one lot would be sent. *)
let () =
  let invalid step =
    match layers [ quiet no_bid no_ask ] step with
    | exception Invalid_argument _ -> ()
    | _ -> failwith "bad ladder accepted"
  in
  invalid (fun () _ q -> Quotes.limit q (-1));
  invalid (fun () _ q ->
      Quotes.limit q 0;
      Quotes.bid q ~price:4 ~lots:1;
      Quotes.bid q ~price:5 ~lots:1;
      Quotes.ask q ~price:5 ~lots:1);
  invalid (fun () _ q ->
      Quotes.limit q 0;
      Quotes.ask q ~price:1 ~lots:max_int;
      Quotes.ask q ~price:2 ~lots:1)

(* We bid 10 and get the sale recorded at 9. The displaced bid is at
   9, so emptying 10 cannot free our new bid at 9. A new bid at 8
   must wait too, even though no one has traded at 8. *)
let () =
  let start = [ quiet no_bid no_ask; [ show Buy 9 2 ], 9, no_ask; [ trade Buy 9 ~born:1 1 ], 9, no_ask ] in
  let sell = [ trade Buy 7 ~born:4 1 ], 7, no_ask in
  let events = start @ [ [ show Buy 9 (-1) ], no_bid, no_ask; [ show Buy 7 3 ], 7, no_ask; sell; sell ] in
  List.iter (fun price ->
      let _, trades = play (day events) [ 10, 1; 10, 1; price, 1 ] in
      assert (trades = [ 2, 10, 1, false; 6, price, 1, false ])) [ 9; 8 ]

(* Conversely, the maker we displaced at 9 is behind a fresh 10.
   Counting that maker at our own price would cost us the second sale. *)
let () =
  let events =
    [ [ show Buy 9 3 ], 9, no_ask;
      [ trade Buy 9 ~born:0 1; show Buy 10 1 ], 10, no_ask;
      [ trade Buy 10 ~born:1 1; trade Buy 9 ~born:0 1 ], 9, no_ask ]
  in
  let _, trades = play (day events) [ 10, 1; 10, 1 ] in
  assert (trades = [ 1, 10, 1, false; 2, 10, 1, false ])

(* A clipped request may be repeated verbatim. It needs another look
   after the old ask's cancel arrives, even if nothing has traded. *)
let () =
  let step =
    let open Pure in
    fun () p (q @ local) ->
      Quotes.limit q 0;
      Quotes.limit q 3;
      if Past.event p = 0 then Quotes.ask q ~price:4 ~lots:3
      else if Past.event p >= 2 then begin
        Quotes.ask q ~price:6 ~lots:3;
        Quotes.ask q ~price:5 ~lots:1;
        if Past.event p = 4 && Past.ask_size p <> 0 then failwith "cancel still in flight";
        if Past.event p = 5 && (Past.ask p <> 5 || Past.ask_at p ~price:6 <> 2) then failwith "room freed"
      end
  in
  let r, _ = layers ~delay:2 (List.init 7 (fun _ -> quiet no_bid no_ask)) step in
  assert (r.sent = 4)
