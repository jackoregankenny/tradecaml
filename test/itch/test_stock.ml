(* Itch.Stock on made-up days. The venue below hides orders before showing
   them, trades some away from their shown price, halts either way and reopens
   with a cross: every ghost in every day must match Ghost's slow answer. *)

(* {1 Writing messages} *)

let body kind fields =
  let b = Buffer.create 64 in
  let rec int width v = if width > 0 then (int (width - 1) (v lsr 8); Buffer.add_char b (Char.chr (v land 255))) in
  Buffer.add_char b kind;
  int 10 1;
  List.iter (function `Int (width, v) -> int width v | `Text s -> Buffer.add_string b s) fields;
  Buffer.contents b

let id n = `Int (8, n)
let qty n = `Int (4, n)
let price n = `Int (4, n)
let name = `Text "TEST    "
let add n side q p = body 'A' [ id n; `Text side; qty q; name; price p ]
let trade n q = body 'E' [ id n; qty q; id 0 ]
let trade_at ?(print = "Y") n q p = body 'C' [ id n; qty q; id 0; `Text print; price p ]
let reduce n q = body 'X' [ id n; qty q ]
let remove n = body 'D' [ id n ]
let replace n n' q p = body 'U' [ id n; id n'; qty q; price p ]
let cross q p = body 'Q' [ `Int (8, q); name; price p; id 0; `Text "H" ]
let action state = body 'H' [ name; `Text state; `Text "     " ]
let operational ?(market = "Q") state = body 'h' [ name; `Text market; `Text state ]

let decode s =
  let n = String.length s in
  let data = Bigarray.Array1.create Bigarray.char Bigarray.c_layout (n + 2) in
  data.{0} <- '\000';
  data.{1} <- Char.chr n;
  String.iteri (fun i c -> data.{i + 2} <- c) s;
  let m = Itch.create data in
  assert (Itch.decode m ~off:0 = Message);
  m

(* {1 A venue} *)

type resting = { n : int; side : Hindsight.side; at : int; mutable left : int; slid : bool }

(* A log of messages consistent with entry-order priority. *)
let day rng =
  let draw k = Random.State.int rng k in
  let log = ref [] and shown = ref [] and hidden = ref [] and next = ref 1 in
  let halted = ref (draw 4 = 0) and resume = ref (action "T") in
  let say m = log := m :: !log in
  let number () = incr next; !next in
  let better side a b = match side with Hindsight.Buy -> a > b | Sell -> a < b in
  let other = function Hindsight.Buy -> Hindsight.Sell | Sell -> Buy in
  (* Where an order can trade: a slid one, a tick better than it shows. *)
  let real o = if o.slid then (match o.side with Buy -> o.at + 1 | Sell -> o.at - 1) else o.at in
  let first a b =
    if real a <> real b then (if better a.side (real a) (real b) then -1 else 1)
    else if a.slid <> b.slid then Bool.compare a.slid b.slid
    else Int.compare a.n b.n
  in
  let hit o q =
    let q = Int.min q o.left in
    say (if o.slid then trade_at o.n q (real o) else trade o.n q);
    o.left <- o.left - q;
    if o.left = 0 then shown := List.filter (fun x -> x != o) !shown;
    q
  in
  let show o =
    say (add o.n (match o.side with Buy -> "B" | Sell -> "S") o.left o.at);
    shown := o :: !shown
  in
  (* Trade a newcomer against the book, then rest what is left. *)
  let rec meet o =
    let makers = List.filter (fun m -> m.side <> o.side && not (better m.side o.at (real m))) !shown in
    match List.sort first makers with
    | m :: _ when o.left > 0 -> o.left <- o.left - hit m o.left; meet o
    | _ -> if o.left > 0 then show o
  in
  let enter () = { n = number (); side = (if draw 2 = 0 then Buy else Sell); at = 100 + draw 9; left = 1 + draw 5; slid = false } in
  let arrive o = if !halted then show o else meet o in
  (* Reopen at [p]: every order through it trades, all of one side's at it and
     the oldest few of the other's. As Nasdaq does, report some of them, print
     the cross, start trading and only then report the rest, with [meanwhile]
     happening in between. *)
  let reopen p ~meanwhile =
    let all = if draw 2 = 0 then Hindsight.Buy else Sell in
    let takes side =
      let mine = List.filter (fun o -> o.side = side) !shown in
      let at = List.filter (fun o -> o.at = p) mine |> List.sort (fun a b -> Int.compare a.n b.n) in
      let few = draw 3 in
      List.filter (fun o -> better side o.at p) mine @ if side = all then at else List.filteri (fun i _ -> i < few) at
    in
    let through = List.sort (fun a b -> Int.compare b.n a.n) (takes Buy @ takes Sell) in
    shown := List.filter (fun o -> not (List.memq o through)) !shown;
    let early = draw (1 + List.length through) in
    let report o = say (trade_at ~print:"N" o.n o.left p) in
    List.iteri (fun i o -> if i < early then report o) through;
    say (cross 10 p);
    say !resume;
    List.iteri (fun i o -> if i >= early then (if draw 3 = 0 then meanwhile (); report o)) through
  in
  if not !halted then say !resume;
  for _ = 1 to 60 do
    match draw 24 with
    | 0 -> hidden := enter () :: !hidden
    | 1 | 2 when !hidden <> [] ->
        let o = List.nth !hidden (draw (List.length !hidden)) in
        hidden := List.filter (fun x -> x != o) !hidden;
        arrive o
    | 3 | 4 when not !halted ->
        (* Slide: shown a tick behind the best opposite price. *)
        let side = if draw 2 = 0 then Hindsight.Buy else Sell in
        let touch = List.filter (fun o -> o.side = other side) !shown |> List.map (fun o -> o.at) |> List.sort Int.compare in
        (match side, touch, List.rev touch with
         | Buy, p :: _, _ -> show { n = number (); side; at = p - 1; left = 1 + draw 5; slid = true }
         | Sell, _, p :: _ -> show { n = number (); side; at = p + 1; left = 1 + draw 5; slid = true }
         | _ -> ())
    | 5 | 6 | 7 when !shown <> [] ->
        let o = List.nth !shown (draw (List.length !shown)) in
        if o.left > 1 then (o.left <- o.left - 1; say (reduce o.n 1))
        else (shown := List.filter (fun x -> x != o) !shown; say (remove o.n))
    | 8 when !shown <> [] ->
        let o = List.nth !shown (draw (List.length !shown)) in
        let o' = { o with n = number (); left = 1 + draw 5; slid = false } in
        shown := o' :: List.filter (fun x -> x != o) !shown;
        say (replace o.n o'.n o'.left o'.at)
    | 9 ->
        if !halted then (halted := false; reopen (100 + draw 9) ~meanwhile:(fun () -> meet (enter ())))
        else begin
          let stop, go = if draw 2 = 0 then action "H", action "T" else operational "H", operational "T" in
          say stop;
          halted := true;
          resume := go
        end
    | _ -> arrive (enter ())
  done;
  List.rev !log

let reopenings = ref 0 and met = ref 0

let check seed =
  let log = day (Random.State.make [| seed |]) in
  let h = Hindsight.create () and tick = 1 + (seed mod 3) in
  let stock = Itch.Stock.create ~tick ~hindsight:h () and plain = Itch.Stock.create () and slow = Ghost.create () in
  let raw = Array.of_list (List.map (fun s -> Auction.read (decode s)) log) in
  let events = Array.of_list (List.map (fun s ->
      let m = decode s in
      assert (Itch.Stock.apply stock m && Itch.Stock.apply plain m);
      let event = Ghost.step slow m in
      Ghost.check_book h slow.live ~at:(Itch.Stock.events stock - 1) ~tick;
      event) log)
  in
  let n, early = Auction.check h ~tick raw in
  reopenings := !reopenings + n;
  met := !met + early;
  assert (Itch.Stock.events stock = Array.length events);
  (* An order the auction took may be passed before that is reported. *)
  if n = 0 then Array.iter (fun (e : Ghost.event) -> assert (not e.jumped)) events;
  Array.iteri (fun at _ ->
      List.iter (fun side ->
          for price = 98 / tick to 111 / tick do
            let want = Ghost.fate events ~at ~side ~price:(price * tick) and got = Hindsight.fill h ~at ~side ~price in
            Ghost.follow h events ~tick ~at ~side ~price ~lots:max_int;
            if want <> got then
              failwith (Printf.sprintf "seed %d: ghost after event %d at %d: followed to %d, Hindsight says %d" seed at price want got)
          done) [ Hindsight.Buy; Sell ]) events

(* {1 The rules, by hand} *)

let follow log =
  let h = Hindsight.create () in
  let s = Itch.Stock.create ~hindsight:h () in
  List.iter (fun m -> assert (Itch.Stock.apply s (decode m))) log;
  s, fun at price -> Hindsight.fill h ~at ~side:Buy ~price

let never = Hindsight.never
let marketable = Hindsight.marketable
let live = action "T"

let () =
  let h = Hindsight.create () in
  let s = Itch.Stock.create ~tick:10 ~hindsight:h () in
  let say m = assert (Itch.Stock.apply s (decode m)) in
  List.iter say [ add 1 "S" 8 101; add 2 "S" 3 109; add 3 "S" 7 120;
                  add 4 "B" 9 99; add 5 "B" 4 80; live; reduce 1 1 ];
  let lots side price = Hindsight.fill_lots h ~at:4 ~event:6 ~side ~price in
  assert (lots Buy 11 = 10 && lots Buy 12 = 17);
  assert (lots Sell 9 = 9 && lots Sell 8 = 13);
  assert (Hindsight.size h ~at:4 ~side:Sell ~price:11 = 11);
  say (trade_at 3 5 113);
  assert (Hindsight.size h ~at:7 ~side:Sell ~price:12 = 2);
  assert (Hindsight.fill_lots h ~at:6 ~event:7 ~side:Sell ~price:11 = 5);
  say (cross 1 115);
  assert (Hindsight.fill_lots h ~at:7 ~event:8 ~side:Buy ~price:12 = max_int);
  assert (Hindsight.fill_lots h ~at:7 ~event:8 ~side:Sell ~price:11 = max_int)

let () =
  (* Order 5 is shown after 9 but was entered before it, so a bid placed in
     between is behind 5 and only 12 is behind that bid. *)
  let s, buy =
    follow [ live; add 3 "B" 1 100; add 9 "B" 1 99; add 5 "B" 1 100; add 12 "B" 1 100; trade 3 1; trade 5 1; trade 12 1 ]
  in
  assert (Md.Orders.count (Itch.Stock.book s) = 1);
  assert (buy 1 100 = 6 && buy 2 100 = 7);
  (* Shown at 100, traded at 101: nobody at 100 or 101 is released. *)
  let _, buy = follow [ live; add 1 "S" 1 102; add 2 "B" 1 100; trade_at 2 1 101 ] in
  assert (buy 1 100 = never && buy 1 101 = never)

let () =
  (* Halted until the first trading action, and trading from the first order
     message after it. *)
  let s, buy = follow [ add 1 "S" 1 101; live; add 2 "S" 1 102 ] in
  assert (Itch.Stock.trading s && buy 0 101 = 2 && buy 1 101 = 2 && buy 2 101 = marketable);
  (* Both kinds of halt must end. Another market's is no concern of ours. *)
  let s, buy =
    follow [ live; add 1 "S" 9 101; operational "H"; action "H"; live; reduce 1 1; operational "T"; reduce 1 1; action "P" ]
  in
  assert (buy 1 101 = marketable && buy 2 101 = 7 && buy 5 101 = 7 && buy 7 101 = marketable && buy 8 101 = never);
  assert (not (Itch.Stock.apply s (decode (operational ~market:"B" "H"))) && not (Itch.Stock.trading s))

let () =
  (* Halted, a bid above the offers waits for the reopening price: 103 is
     ahead of the bid that trades, 102 meets the offer left there. *)
  let bulk n p = trade_at ~print:"N" n 1 p in
  let _, buy =
    follow [ live; add 1 "S" 1 102; action "H"; add 2 "B" 1 103; bulk 2 102; cross 1 102; live; add 3 "S" 1 105 ] in
  assert (buy 1 102 = marketable && buy 3 103 = 4 && buy 3 102 = 7 && buy 3 101 = never);
  (* Once the bid's part is reported, the offer is alone in the book but
     already sold, whatever comes next. A bid at 102 has no claim on it. *)
  let sold rest = follow ([ live; action "H"; add 1 "S" 1 101; add 2 "B" 1 103; bulk 2 102 ] @ rest @ [ add 3 "S" 1 105 ]) in
  List.iter (fun rest ->
      let _, buy = sold rest in
      assert (buy 3 102 = never && buy 3 103 = 4))
    [ [ cross 1 102; live; bulk 1 102 ]; [ live; bulk 1 102; cross 1 102 ]; [ live; cross 1 102; bulk 1 102 ]; [ bulk 1 102; cross 1 102; live ] ];
  (* Orders arriving among the late reports don't start trading while an offer
     the auction must have taken is still in the book, and a late report has
     nothing for a bid placed after the print. *)
  let _, buy =
    follow [ live; action "H"; add 1 "S" 1 101; add 2 "B" 1 103; bulk 2 102; cross 1 102; live; add 3 "B" 1 99;
             bulk 1 102; add 4 "B" 1 98; add 5 "S" 1 102 ] in
  assert (List.for_all (fun at -> buy at 101 = never && buy at 102 = 10) [ 3; 4; 5; 6; 7; 8; 9 ]);
  let _, buy = follow [ add 1 "B" 1 105; add 2 "S" 1 101; bulk 2 102; cross 1 102; live; add 3 "S" 1 110; bulk 1 102 ] in
  assert (buy 1 103 = 3 && buy 3 103 = never && buy 5 103 = never);
  (* At the price itself a late report still says who was first. *)
  let _, buy =
    follow [ add 1 "B" 1 102; add 2 "S" 2 101; add 3 "B" 1 102; add 4 "B" 1 102; bulk 2 102; cross 2 102; live; bulk 3 102; bulk 1 102 ] in
  assert (buy 0 102 = 7 && buy 2 102 = never && buy 5 102 = never);
  (* If the venue cancels, replaces or trims what the auction should have
     taken, that settles it too. *)
  List.iter (fun gone ->
      let _, buy = follow [ add 1 "S" 2 101; cross 9 102; live; gone; add 9 "S" 1 104 ] in
      assert (buy 4 104 = marketable))
    [ remove 1; replace 1 5 1 103; reduce 1 2; trade 1 2 ];
  (* An order entered before the auction but shown after it was not in it, so
     it does not hold trading up and its trades are its own. *)
  let start = [ add 10 "B" 1 101; add 11 "S" 1 99; bulk 10 100; cross 1 100; live ] in
  let _, buy = follow (start @ [ bulk 11 100; add 5 "B" 1 101; add 12 "S" 1 103 ]) in
  assert (buy 7 103 = marketable);
  let _, buy = follow (start @ [ add 5 "B" 1 101; bulk 11 100; add 12 "S" 1 104; bulk 5 100 ]) in
  assert (buy 7 104 = marketable && buy 7 102 = 8);
  let _, buy = follow [ add 10 "S" 1 105; cross 1 100; live; add 5 "B" 1 100; bulk 5 100 ] in
  assert (buy 3 101 = 4);
  (* The next halt forgets the auction: an order left over from one can trade
     in the next at the same price. *)
  List.iter (fun (stop, go) ->
      let _, buy =
        follow [ add 1 "B" 2 100; add 2 "S" 1 99; bulk 2 100; cross 1 100; live; bulk 1 100; add 3 "S" 1 103; stop;
                 add 4 "S" 1 99; bulk 1 100; cross 1 100; go; bulk 4 100 ] in
      assert (buy 8 101 = 9)) [ action "H", live; operational "H", operational "T" ];
  (* The flag means nothing outside an auction. *)
  let _, buy = follow [ live; add 1 "B" 1 100; add 2 "S" 1 105; bulk 1 99 ] in
  assert (buy 2 100 = 3);
  let _, buy = follow [ live; add 1 "B" 1 100; cross 5 100; add 2 "S" 1 105; bulk 1 100 ] in
  assert (buy 3 101 = 4);
  (* Nor for an order shown short of the auction's price, so not in it. *)
  let _, buy = follow [ add 1 "B" 1 101; cross 5 102; live; add 2 "S" 1 105; bulk 1 102 ] in
  assert (buy 3 103 = 4);
  let _, buy = follow [ add 1 "B" 1 101; cross 5 102; live; add 2 "S" 1 105; bulk 1 101 ] in
  assert (buy 3 102 = 4);
  (* A bulk execution while already trading interrupts nothing. *)
  let _, buy = follow [ live; add 1 "S" 1 101; add 2 "B" 2 100; bulk 2 100 ] in
  assert (buy 3 101 = marketable)

let () =
  let invalid f = match f () with exception Invalid_argument _ -> true | _ -> false in
  (* A contradiction leaves the book, the count and the record alone. *)
  let ids = List.init 16 (fun i -> i + 1) in
  let s, buy = follow (live :: List.map (fun i -> add i "S" 2 (100 + i)) ids @ [ remove 16 ]) in
  let before = Itch.Stock.events s in
  List.iter (fun m -> assert (invalid (fun () -> Itch.Stock.apply s (decode m))))
    [ trade 77 1; reduce 1 9; remove 16; add 1 "B" 1 100; add 20 "?" 1 100; replace 77 78 1 100;
      (* Numbers are never given out twice. *)
      add 16 "S" 1 100; replace 15 15 1 100; replace 15 16 1 100 ];
  assert (Itch.Stock.events s = before && Md.Orders.count (Itch.Stock.book s) = 15 && buy 16 100 = never);
  assert (Itch.Stock.apply s (decode (replace 15 17 1 100)) && buy 16 100 = before);
  let s, _ = follow [ live; add 5 "B" 1 100; add 3 "B" 1 100 ] in
  assert (invalid (fun () -> Itch.Stock.apply s (decode (replace 3 3 1 101))));
  assert (not (Itch.Stock.apply s (decode (body 'S' [ `Text "Q" ]))));
  let used = Hindsight.create () in
  ignore (Hindsight.begin_event used : int);
  Hindsight.touch used ~bid:min_int ~ask:max_int;
  assert (invalid (fun () -> Itch.Stock.create ~hindsight:used ()));
  let finished = Hindsight.create () in
  let s = Itch.Stock.create ~hindsight:finished () in
  Hindsight.freeze finished;
  assert (invalid (fun () -> Itch.Stock.apply s (decode (add 1 "B" 1 100))));
  assert (Itch.Stock.events s = 0 && Md.Orders.count (Itch.Stock.book s) = 0)

let () =
  for seed = 1 to 400 do check seed done;
  Printf.printf "stock: %d reopenings checked, %d early meetings\n" !reopenings !met
