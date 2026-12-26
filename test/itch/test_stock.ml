(* Itch.Stock on made-up days. The venue below hides orders before showing
   them, trades some away from their shown price, halts and reopens with a
   cross: every ghost in every day must match Ghost's slow answer. *)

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
let trade_at n q p = body 'C' [ id n; qty q; id 0; `Text "Y"; price p ]
let reduce n q = body 'X' [ id n; qty q ]
let remove n = body 'D' [ id n ]
let replace n n' q p = body 'U' [ id n; id n'; qty q; price p ]
let cross q p = body 'Q' [ `Int (8, q); name; price p; id 0; `Text "H" ]
let action state = body 'H' [ name; `Text state; `Text "     " ]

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
  let log = ref [] and shown = ref [] and hidden = ref [] and next = ref 1 and halted = ref false in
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
  let clear p =
    List.iter (fun side ->
        List.filter (fun o -> o.side = side && better side (real o) p) !shown
        |> List.sort first
        |> List.iter (fun o -> ignore (hit o o.left : int))) [ Hindsight.Buy; Sell ];
    say (cross 10 p)
  in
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
        if !halted then (say (action "T"); halted := false; clear (100 + draw 9))
        else (say (action "H"); halted := true)
    | _ -> arrive (enter ())
  done;
  List.rev !log

let check seed =
  let log = day (Random.State.make [| seed |]) in
  let h = Hindsight.create () and tick = 1 + (seed mod 3) in
  let stock = Itch.Stock.create ~tick ~hindsight:h () and plain = Itch.Stock.create () and slow = Ghost.create () in
  let events = Array.of_list (List.map (fun s ->
      let m = decode s in
      assert (Itch.Stock.apply stock m && Itch.Stock.apply plain m);
      Ghost.step slow m) log)
  in
  assert (Itch.Stock.events stock = Array.length events);
  Array.iter (fun (e : Ghost.event) -> assert (not e.jumped)) events;
  Array.iteri (fun at _ ->
      List.iter (fun side ->
          for price = 98 / tick to 111 / tick do
            let want = Ghost.fate events ~at ~side ~price:(price * tick) and got = Hindsight.fill h ~at ~side ~price in
            if want <> got then
              failwith (Printf.sprintf "seed %d: ghost after event %d at %d: followed to %d, Hindsight says %d" seed at price want got)
          done) [ Hindsight.Buy; Sell ]) events

(* {1 The three rules, by hand} *)

let follow log =
  let h = Hindsight.create () in
  let s = Itch.Stock.create ~hindsight:h () in
  List.iter (fun m -> assert (Itch.Stock.apply s (decode m))) log;
  s, fun at price -> Hindsight.fill h ~at ~side:Buy ~price

let () =
  (* Order 5 is shown after 9 but was entered before it, so a bid placed in
     between is behind 5 and only 12 is behind that bid. *)
  let s, buy = follow [ add 3 "B" 1 100; add 9 "B" 1 99; add 5 "B" 1 100; add 12 "B" 1 100; trade 3 1; trade 5 1; trade 12 1 ] in
  assert (Md.Orders.count (Itch.Stock.book s) = 1);
  assert (buy 0 100 = 5 && buy 1 100 = 6);
  (* Shown at 100, traded at 101: nobody at 100 or 101 is released. *)
  let _, buy = follow [ add 1 "S" 1 102; add 2 "B" 1 100; trade_at 2 1 101 ] in
  assert (buy 0 100 = Hindsight.never && buy 0 101 = Hindsight.never);
  (* Halted, a bid above the offers waits for the reopening price. *)
  let s, buy = follow [ add 1 "S" 1 102; action "H"; add 2 "B" 1 103; action "T"; trade 2 1; cross 1 102 ] in
  assert (Itch.Stock.trading s && buy 0 102 = Hindsight.marketable);
  (* 103 is ahead of the bid that trades; 102 meets the offer left there. *)
  assert (buy 1 103 = 4 && buy 1 102 = 4 && buy 1 101 = Hindsight.never);
  (* A contradiction leaves the book, the count and the record alone. *)
  let refused m = match Itch.Stock.apply s (decode m) with exception Invalid_argument _ -> true | _ -> false in
  let before = Itch.Stock.events s in
  assert (refused (trade 77 1) && refused (add 1 "B" 1 100) && refused (reduce 1 9) && refused (remove 2));
  assert (Itch.Stock.events s = before && Md.Orders.count (Itch.Stock.book s) = 1 && buy 0 101 = Hindsight.never);
  assert (not (Itch.Stock.apply s (decode (body 'S' [ `Text "Q" ]))))

let () =
  for seed = 1 to 400 do check seed done
