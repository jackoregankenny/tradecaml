open Working

let () =
  let w = Working.create () in
  Working.want w Buy ~price:99 ~lots:10;
  Working.update w ~limit:50;
  let #{ id; action; side; price; total } = Working.take w in
  assert (action = New && side = Buy && price = 99 && total = 10);
  (* … send it, and hear back. *)
  Working.accepted w id ~price:99 ~left:10;
  Working.filled w id ~price:99 ~lots:4;
  assert (Working.position w = 4 && Working.could_buy w = 6)

let () =
  let orders = Working.create () in
  Working.want orders Buy ~price:99 ~lots:10;
  Working.update orders ~limit:10;             (* a new order for ten *)
  Working.want orders Buy ~price:98 ~lots:10;
  Working.update orders ~limit:10;             (* move it, before any answer *)
  let #{ id = first; action; price; total; _ } = Working.take orders in
  assert (action = New && price = 99 && total = 10);
  let #{ id; action; price; total; _ } = Working.take orders in
  assert (id = first && action = Move && price = 98 && total = 10);
  assert (Working.unsent orders = 0 && Working.could_buy orders = 10)

let invalid name f =
  match f () with
  | exception Invalid_argument msg -> assert (String.starts_with ~prefix:("Working." ^ name ^ ":") msg)
  | _ -> failwith ("expected Invalid_argument from " ^ name)

let expect w what dir tick lots =
  let n = unsent w in
  let #{ id; action; side; price; total } = take w in
  if action <> what || side <> dir || price <> tick || total <> lots then begin
    let describe action side tick lots =
      let name = match action with New -> "New" | Reduce -> "Reduce" | Move -> "Move" | Cancel -> "Cancel" in
      name ^ (if side = Buy then " Buy " else " Sell ") ^ string_of_int lots ^ " at " ^ string_of_int tick
    in
    failwith ("expected " ^ describe what dir tick lots ^ ", got " ^ describe action side price total)
  end;
  assert (unsent w = n - 1 && Working.side id = dir);
  id

let rest w dir price lots =
  let id = place w dir ~price ~lots in
  assert (expect w New dir price lots = id);
  accepted w id ~price ~left:lots;
  id

let quote ?(limit = no_limit) w bids asks =
  let add dir (price, lots) = want w dir ~price ~lots in
  List.iter (add Buy) bids;
  List.iter (add Sell) asks;
  update w ~limit

let ids w =
  let all = ref [] in
  iter w (fun id -> all := id :: !all);
  List.rev !all

let () =
  let w = create () in
  assert (no_limit = -1 && count w = 0 && unsent w = 0 && ids w = []);
  assert (best w Buy = min_int && best w Sell = max_int);
  assert (wanted w Buy = 0 && wanted_at w Sell ~price:0 = 0);
  assert (cash w = 0 && position w = 0 && bought w = 0 && sold w = 0);
  assert (could_buy w = 0 && could_sell w = 0);
  invalid "take" (fun () -> let #{ id; _ } = take w in id);
  List.iter (fun price ->
      want w Buy ~price ~lots:10;
      want w Sell ~price ~lots:10;
      invalid "place" (fun () -> place w Buy ~price ~lots:1)) [min_int; max_int];
  List.iter (fun lots ->
      want w Sell ~price:0 ~lots;
      invalid "place" (fun () -> place w Sell ~price:0 ~lots)) [0; -1];
  update w ~limit:1;
  assert (unsent w = 0)

let () =
  let w = create () in
  let low = min_int + 1 and high = max_int - 1 in
  quote w [low, 1; -1, 2; low, 3] [high, 3; 0, 2];
  assert (best w Buy = -1 && best w Sell = 0);
  assert (wanted_at w Buy ~price:low = 4 && could_buy w = 6 && could_sell w = 5);
  let a = expect w New Buy (-1) 2 in
  let b = expect w New Buy low 4 in
  let c = expect w New Sell 0 2 in
  let d = expect w New Sell high 3 in
  assert (a < b && b < c && c < d && ids w = [a; b; c; d]);
  quote w [low, 4; -1, 2] [0, 2; high, 3];
  assert (unsent w = 0);
  want w Buy ~price:1 ~lots:10;
  assert (best w Buy = -1 && wanted w Buy = 6);
  invalid "update" (fun () -> quote w [] [1, 1]);
  invalid "update" (fun () -> quote w [2, 1] [1, 1]);
  invalid "update" (fun () -> quote ~limit:(-2) w [2, 1] []);
  assert (unsent w = 0 && wanted w Buy = 6 && wanted w Sell = 5);
  update w ~limit:no_limit;
  assert (unsent w = 4 && wanted w Buy = 0 && wanted w Sell = 0);
  assert (expect w Cancel Buy (-1) 0 = a);
  assert (expect w Cancel Buy low 0 = b);
  assert (expect w Cancel Sell 0 0 = c);
  assert (expect w Cancel Sell high 0 = d)

(* The first mover skips the best bid, which needs only two. The next
   cannot fit anywhere and takes those two. The last is cancelled. *)
let () =
  let w = create () in
  let a = rest w Buy 10 5 in
  let b = rest w Buy 10 6 in
  let c = rest w Buy 9 1 in
  let d = rest w Buy 8 4 in
  let e = rest w Buy 8 3 in
  let f = rest w Buy 7 3 in
  let g = rest w Sell 15 3 in
  let h = rest w Sell 16 2 in
  quote w [7, 2; 8, 3; 11, 5; 12, 2] [17, 7; 15, 2; 18, 1];
  assert (expect w Cancel Buy 8 0 = e);
  assert (expect w Reduce Buy 8 3 = d);
  assert (expect w Reduce Buy 7 2 = f);
  assert (expect w Move Buy 11 5 = a);
  assert (expect w Move Buy 12 2 = b);
  assert (expect w Cancel Buy 9 0 = c);
  assert (expect w Reduce Sell 15 2 = g);
  assert (expect w Move Sell 17 2 = h);
  let i = expect w New Sell 17 5 in
  let j = expect w New Sell 18 1 in
  assert (i > h && j > i && unsent w = 0);
  assert (could_buy w = 22 && wanted w Buy = 12 && wanted w Sell = 10)

(* At the same price an increase joins behind the others. A reduction
   keeps priority, including when a later move is refused. *)
let () =
  let w = create () in
  let a = rest w Buy 9 4 in
  let b = rest w Buy 9 3 in
  change w a ~price:9 ~lots:5;
  assert (expect w Move Buy 9 5 = a);
  accepted w a ~price:9 ~left:5;
  change w b ~price:9 ~lots:2;
  change w b ~price:8 ~lots:2;
  assert (expect w Reduce Buy 9 2 = b);
  assert (expect w Move Buy 8 2 = b);
  accepted w b ~price:9 ~left:2;
  let c = rest w Buy 9 1 in
  rejected w b;
  quote w [9, 1] [];
  assert (expect w Cancel Buy 9 0 = c);
  assert (expect w Cancel Buy 9 0 = a);
  assert (expect w Reduce Buy 9 1 = b);
  assert (unsent w = 0)

(* A refused move followed by a reduction still rests at the old price. *)
let () =
  let w = create () in
  let a = rest w Sell 10 4 in
  change w a ~price:11 ~lots:4;
  change w a ~price:11 ~lots:2;
  assert (expect w Move Sell 11 4 = a);
  assert (expect w Reduce Sell 11 2 = a);
  rejected w a;
  assert (best w Sell = 10 && wanted w Sell = 2 && could_sell w = 4);
  accepted w a ~price:10 ~left:2;
  assert (price w a = 10 && left w a = 2);
  quote w [] [11, 2];
  assert (expect w Move Sell 11 2 = a);
  rejected w a;
  quote w [] [11, 2];
  assert (expect w Move Sell 11 2 = a)

(* Or at the price it named, ahead of anything sent there since. *)
let () =
  let w = create () in
  let a = rest w Sell 10 4 in
  change w a ~price:11 ~lots:4;
  change w a ~price:11 ~lots:2;
  ignore (expect w Move Sell 11 4 : int);
  ignore (expect w Reduce Sell 11 2 : int);
  let b = rest w Sell 11 1 in
  rejected w a;
  accepted w a ~price:11 ~left:2;
  assert (price w a = 11 && wanted_at w Sell ~price:11 = 3 && best w Sell = 11);
  quote w [] [11, 2];
  assert (expect w Cancel Sell 11 0 = b)

(* A request for more at the same price leaves the old order alone. *)
let () =
  let w = create () in
  let a = rest w Buy 3 2 in
  quote w [3, 5] [];
  let b = expect w New Buy 3 3 in
  assert (a <> b && unanswered w a = 0);
  quote w [3, 4] [];
  assert (expect w Reduce Buy 3 2 = b);
  rejected w b;
  accepted w b ~price:3 ~left:2;
  assert (not (live w b) && wanted w Buy = 2 && could_buy w = 2)

(* Best prices have first call on the limit. A cancellation doesn't
   buy any room, even if the market moves before its answer. *)
let () =
  let w = create () in
  quote ~limit:5 w [9, 4; 10, 3] [13, 4; 12, 4];
  let a = expect w New Buy 10 3 in
  let b = expect w New Buy 9 2 in
  let c = expect w New Sell 12 4 in
  let d = expect w New Sell 13 1 in
  List.iter (fun (id, price, left) -> accepted w id ~price ~left) [a, 10, 3; b, 9, 2; c, 12, 4; d, 13, 1];
  quote ~limit:2 w [9, 4; 10, 3] [13, 4; 12, 4];
  assert (expect w Reduce Buy 10 2 = a);
  assert (expect w Cancel Buy 9 0 = b);
  assert (expect w Reduce Sell 12 2 = c);
  assert (expect w Cancel Sell 13 0 = d);
  assert (could_buy w = 5 && could_sell w = 5 && wanted w Buy = 2 && wanted w Sell = 2);
  filled w b ~price:9 ~lots:2;
  quote ~limit:5 w [10, 5] [12, 7];
  let e = expect w New Sell 12 2 in
  assert (unsent w = 0 && could_sell w = 7 && position w = 2);
  accepted w a ~price:10 ~left:2;
  rejected w e;
  quote ~limit:5 w [10, 5] [12, 7];
  ignore (expect w New Buy 10 1 : int);
  ignore (expect w New Sell 12 2 : int);
  assert (could_buy w = 3 && could_sell w = 7)

(* Totals include trades. A later increase, even untaken, can be the
   largest amount at risk. Taking it doesn't change that amount. *)
let () =
  let w = create () in
  let a = place w Buy ~price:10 ~lots:6 in
  assert (live w a && price w a = 10 && left w a = 0 && traded w a = 0 && unanswered w a = 1);
  change w a ~price:10 ~lots:6;
  assert (expect w New Buy 10 6 = a);
  filled w a ~price:9 ~lots:2;
  assert (left w a = 4 && traded w a = 2 && unanswered w a = 0);
  change w a ~price:11 ~lots:8;
  change w a ~price:11 ~lots:3;
  change w a ~price:11 ~lots:3;
  assert (could_buy w = 8 && wanted w Buy = 3 && price w a = 10 && best w Buy = 11);
  assert (expect w Move Buy 11 10 = a);
  assert (expect w Reduce Buy 11 5 = a);
  filled w a ~price:10 ~lots:1;
  assert (could_buy w = 7 && wanted w Buy = 2 && left w a = 3 && unanswered w a = 2);
  accepted w a ~price:11 ~left:6;
  assert (price w a = 11 && left w a = 6 && could_buy w = 6 && wanted w Buy = 2);
  filled w a ~price:11 ~lots:3;
  assert (wanted w Buy = 0 && best w Buy = min_int && could_buy w = 3);
  rejected w a;
  assert (wanted w Buy = 3 && traded w a = 6);
  change w a ~price:20 ~lots:0;
  change w a ~price:19 ~lots:0;
  assert (expect w Cancel Buy 11 6 = a && unsent w = 0);
  rejected w a;
  assert (wanted w Buy = 3);
  quote w [] [];
  assert (expect w Cancel Buy 11 6 = a);
  accepted w a ~price:11 ~left:0;
  assert (count w = 0 && could_buy w = 0 && cash w = -61)

let () =
  let w = create () in
  let a = place w Sell ~price:4 ~lots:10 in
  change w a ~price:5 ~lots:8;
  assert (expect w New Sell 4 10 = a);
  dropped w a ~lots:4;
  assert (unanswered w a = 1 && left w a = 6 && traded w a = 0);
  assert (could_sell w = 8 && wanted w Sell = 8 && sold w = 0 && cash w = 0);
  assert (expect w Move Sell 5 8 = a);
  rejected w a;
  assert (could_sell w = 6 && wanted w Sell = 6);
  dropped w a ~lots:1;
  assert (wanted w Sell = 5 && could_sell w = 5);
  dropped w a ~lots:5;
  assert (count w = 0 && position w = 0)

(* Drop interleaved unsent messages without disturbing the other orders. *)
let () =
  let w = create () in
  let a = rest w Sell 12 4 in
  let b = place w Buy ~price:9 ~lots:1 in
  change w a ~price:13 ~lots:7;
  let c = place w Buy ~price:8 ~lots:2 in
  change w b ~price:7 ~lots:3;
  change w a ~price:14 ~lots:1;
  let d = place w Sell ~price:15 ~lots:4 in
  found w b ~price:9 ~left:5;
  assert (unsent w = 4 && unanswered w b = 0 && could_buy w = 7);
  filled w a ~price:12 ~lots:4;
  assert (unsent w = 2 && count w = 3);
  assert (expect w New Buy 8 2 = c);
  assert (expect w New Sell 15 4 = d);
  change w c ~price:6 ~lots:7;
  change w c ~price:5 ~lots:8;
  assert (expect w Move Buy 6 7 = c);
  found w c ~price:9 ~left:2;
  assert (unanswered w c = 0 && unsent w = 0 && best w Buy = 9);
  quote w [9, 6] [15, 4];
  assert (expect w Reduce Buy 9 1 = c);
  found w c ~price:9 ~left:0;
  assert (could_buy w = 5 && wanted w Buy = 5);
  closed w d;
  closed w b;
  assert (count w = 0 && could_sell w = 0)

let () =
  let w = create () in
  let a = rest w Buy 7 3 in
  let b = rest w Buy 7 3 in
  change w a ~price:6 ~lots:9;
  found w a ~price:7 ~left:5;
  quote w [7, 7] [];
  assert (expect w Reduce Buy 7 2 = b);
  assert (unsent w = 0)

(* A late fill still belongs to the old order, though its slot is busy. *)
let () =
  let w = create () in
  let a = rest w Sell 7 1 in
  let s = slot w a in
  closed w a;
  let b = rest w Buy 5 2 in
  assert (slot w b = s && s = 0 && side a = Sell && b > a);
  accepted w a ~price:7 ~left:2;
  rejected w a;
  dropped w a ~lots:2;
  found w a ~price:4 ~left:1;
  closed w a;
  change w a ~price:5 ~lots:1;
  filled w a ~price:7 ~lots:3;
  filled w b ~price:5 ~lots:1;
  assert (sold w = 3 && bought w = 1 && position w = -2 && cash w = 16);
  assert (count w = 1 && unsent w = 0 && could_buy w = 1 && could_sell w = 0);
  List.iter (fun (name, f) -> invalid name (fun () -> f w a))
    ["slot", slot; "price", price; "left", left; "traded", traded; "could_trade", could_trade;
     "unanswered", unanswered]

let () =
  let w = create () in
  let a = place w Buy ~price:0 ~lots:1 in
  let bad id =
    assert (not (live w id));
    invalid "change" (fun () -> change w id ~price:1 ~lots:0);
    invalid "closed" (fun () -> closed w id);
    invalid "found" (fun () -> found w id ~price:1 ~left:1);
    invalid "filled" (fun () -> filled w id ~price:1 ~lots:1);
    invalid "dropped" (fun () -> dropped w id ~lots:1);
    invalid "accepted" (fun () -> accepted w id ~price:1 ~left:1);
    invalid "rejected" (fun () -> rejected w id)
  in
  List.iter bad [min_int; -1; 0; a lxor 1; a + 2; max_int];
  invalid "filled" (fun () -> filled w a ~price:1 ~lots:1);
  invalid "dropped" (fun () -> dropped w a ~lots:1);
  let no_answer () =
    invalid "accepted" (fun () -> accepted w a ~price:1 ~left:1);
    invalid "rejected" (fun () -> rejected w a)
  in
  no_answer ();
  assert (expect w New Buy 0 1 = a);
  invalid "accepted" (fun () -> accepted w a ~price:0 ~left:(-1));
  invalid "accepted" (fun () -> accepted w a ~price:max_int ~left:0);
  invalid "found" (fun () -> found w a ~price:0 ~left:(-1));
  invalid "change" (fun () -> change w a ~price:0 ~lots:(-1));
  List.iter (fun price ->
      invalid "change" (fun () -> change w a ~price ~lots:0);
      invalid "found" (fun () -> found w a ~price ~left:0)) [min_int; max_int];
  List.iter (fun lots ->
      invalid "filled" (fun () -> filled w a ~price:0 ~lots);
      invalid "dropped" (fun () -> dropped w a ~lots)) [0; -1];
  assert (unanswered w a = 1 && left w a = 0 && position w = 0);
  accepted w a ~price:0 ~left:2;
  no_answer ();
  change w a ~price:0 ~lots:1;
  no_answer ();
  closed w a;
  assert (count w = 0 && unsent w = 0 && cash w = 0)

(* The second side overflows. Even the first must have sent nothing. *)
let () =
  let w = create () in
  let a = rest w Sell 9 max_int in
  invalid "place" (fun () -> place w Sell ~price:10 ~lots:1);
  quote w [] [];
  assert (expect w Cancel Sell 9 0 = a);
  want w Sell ~price:10 ~lots:max_int;
  invalid "want" (fun () -> want w Sell ~price:11 ~lots:1);
  invalid "update" (fun () -> quote w [1, 1] []);
  assert (unsent w = 0 && count w = 1 && could_sell w = max_int && wanted w Sell = 0);
  rejected w a;
  assert (wanted w Sell = max_int);
  quote ~limit:max_int w [1, 1] [9, max_int];
  ignore (expect w New Buy 1 1 : int);
  assert (unsent w = 0)

let () =
  let w = create () in
  let a = rest w Sell 0 1 in
  let b = place w Sell ~price:1 ~lots:(max_int - 1) in
  assert (expect w New Sell 1 (max_int - 1) = b);
  invalid "accepted" (fun () -> accepted w b ~price:1 ~left:max_int);
  invalid "found" (fun () -> found w b ~price:2 ~left:max_int);
  invalid "change" (fun () -> change w a ~price:0 ~lots:2);
  assert (unanswered w b = 1 && price w b = 1 && left w b = 0 && could_sell w = max_int);
  filled w b ~price:0 ~lots:1;
  closed w a;
  invalid "change" (fun () -> change w b ~price:0 ~lots:max_int);
  assert (traded w b = 1 && left w b = max_int - 2 && unsent w = 0)

(* Neither the implicit acceptance nor half a fill may survive overflow. *)
let () =
  let w = create () in
  let a = place w Buy ~price:1 ~lots:4 in
  assert (expect w New Buy 1 4 = a);
  adjust w Buy ~price:0 ~lots:(max_int - 1);
  invalid "filled" (fun () -> filled w a ~price:3 ~lots:2);
  invalid "adjust" (fun () -> adjust w Buy ~price:3 ~lots:2);
  invalid "adjust" (fun () -> adjust w Sell ~price:3 ~lots:0);
  assert (left w a = 0 && unanswered w a = 1 && cash w = 0 && bought w = max_int - 1);
  filled w a ~price:3 ~lots:1;
  assert (left w a = 3 && unanswered w a = 0 && cash w = -3 && bought w = max_int)

(* Too much cash must not stop a trade from counting. *)
let () =
  let w = create () in
  let price = 2_000_000_000 in
  adjust w Sell ~price ~lots:3;
  if Sys.int_size > 32 then assert (cash w = 3 * price) else invalid "cash" (fun () -> cash w);
  adjust w Buy ~price ~lots:2;
  assert (cash w = price && position w = -1);
  adjust w Sell ~price:max_int ~lots:(max_int - 3);
  invalid "cash" (fun () -> cash w);
  adjust w Buy ~price:max_int ~lots:(max_int - 3);
  invalid "cash" (fun () -> cash w);
  assert (position w = -1)

(* The lowest [int] is a fair answer. *)
let () =
  let w = create () in
  adjust w Buy ~price:65_536 ~lots:32_768;
  assert (cash w = -65_536 * 32_768)

(* FIX lets a change bring back an order that has all traded. The lots it
   could add count until the exchange answers. *)
let () =
  let w = create () in
  let revive () =
    let id = rest w Buy 9 10 in
    change w id ~price:8 ~lots:10;
    assert (expect w Move Buy 8 10 = id);
    dropped w id ~lots:4;
    filled w id ~price:9 ~lots:6;
    assert (live w id && left w id = 0 && could_trade w id = 4 && unanswered w id = 1);
    id
  in
  let a = revive () in
  quote ~limit:10 w [8, 10] [];
  assert (unsent w = 0);
  accepted w a ~price:8 ~left:4;
  filled w a ~price:8 ~lots:4;
  assert (count w = 0 && position w = 10);
  rejected w (revive ());
  assert (count w = 0 && could_buy w = 0);
  closed w (revive ());
  assert (count w = 0 && could_buy w = 0)

(* It has finished if nothing sent could give it more. *)
let () =
  let w = create () in
  let a = rest w Sell 12 5 in
  change w a ~price:12 ~lots:2;
  assert (expect w Reduce Sell 12 2 = a);
  filled w a ~price:12 ~lots:5;
  assert (not (live w a));
  let b = rest w Sell 12 2 in
  change w b ~price:13 ~lots:6;
  filled w b ~price:12 ~lots:2;
  assert (count w = 0 && unsent w = 0)

(* With the increase to six refused, the reduction to four adds two lots. *)
let () =
  let w = create () in
  let a = rest w Buy 8 2 in
  let b = rest w Buy 8 2 in
  change w a ~price:8 ~lots:6;
  change w a ~price:8 ~lots:4;
  assert (expect w Move Buy 8 6 = a && expect w Reduce Buy 8 4 = a);
  rejected w a;
  accepted w a ~price:8 ~left:4;
  quote w [8, 5] [];
  assert (expect w Reduce Buy 8 3 = a && unanswered w b = 0)

let () =
  let w = create () in
  let a = rest w Sell 0 max_int in
  filled w a ~price:0 ~lots:max_int;
  let b = rest w Sell 1 1 in
  invalid "filled" (fun () -> filled w b ~price:1 ~lots:1);
  assert (cash w = 0 && sold w = max_int && left w b = 1 && traded w b = 0);
  quote ~limit:(max_int - 1) w [0, max_int] [1, 1];
  ignore (expect w New Buy 0 max_int : int);
  assert (expect w Cancel Sell 1 0 = b);
  assert (could_buy w = max_int && position w = -max_int)

(* One order stays while many others reuse the same slot. *)
let () =
  let w = create () in
  let a = rest w Sell 10 2 in
  let previous = ref a in
  for i = 1 to 10_000 do
    let b = place w Buy ~price:(-i) ~lots:1 in
    assert (b > !previous && slot w b = 1 && slot w a = 0);
    closed w b;
    previous := b
  done;
  let others = List.init 100 (fun i -> place w Buy ~price:(i - 50) ~lots:1) in
  assert (ids w = a :: others && count w = 101);
  List.iteri (fun i id -> assert (slot w id = i + 1)) others;
  iter w (fun id -> if id <> a then closed w id);
  assert (ids w = [a] && unsent w = 0 && best w Buy = min_int);
  filled w a ~price:10 ~lots:2;
  assert (count w = 0 && cash w = 20)

(* Two orders with messages both taken and untaken. After the first
   rejection its later messages can still have answers. *)
let () =
  let w = create () in
  let a = rest w Buy 3 2 in
  let b = rest w Buy 4 3 in
  change w a ~price:2 ~lots:12;
  change w b ~price:4 ~lots:1;
  change w a ~price:1 ~lots:7;
  change w b ~price:5 ~lots:9;
  change w a ~price:1 ~lots:4;
  assert (could_buy w = 21 && wanted w Buy = 13);
  assert (expect w Move Buy 2 12 = a);
  assert (expect w Reduce Buy 4 1 = b);
  assert (expect w Move Buy 1 7 = a);
  rejected w a;
  assert (could_buy w = 16 && price w a = 3 && wanted_at w Buy ~price:1 = 4);
  accepted w a ~price:1 ~left:7;
  assert (price w a = 1 && left w a = 7 && unanswered w a = 1);
  filled w b ~price:4 ~lots:3;
  assert (could_buy w = 7 && unsent w = 1);
  assert (expect w Reduce Buy 1 4 = a);
  accepted w a ~price:1 ~left:4;
  assert (could_buy w = 4 && wanted w Buy = 4 && unsent w = 0)

let () =
  let w = create () in
  let a = place w Buy ~price:3 ~lots:2 in
  assert (expect w New Buy 3 2 = a);
  for price = 4 to 500 do change w a ~price ~lots:price done;
  let b = place w Sell ~price:501 ~lots:1 in
  assert (unanswered w a = 498 && unsent w = 498);
  rejected w a;
  assert (unsent w = 1 && expect w New Sell 501 1 = b);
  change w b ~price:500 ~lots:3;
  assert (expect w Move Sell 500 3 = b);
  assert (unsent w = 0 && could_buy w = 0 && could_sell w = 3)

let () =
  if Sys.backend_type = Native then begin
    let before = Gc.allocated_bytes () in
    let w = Sys.opaque_identity (create ()) in
    let words = (Gc.allocated_bytes () -. before) /. float (Sys.word_size / 8) in
    assert (count w = 0 && words < 100.)
  end

let () =
  let w = create () in
  quote w [9, 3] [];
  want w Buy ~price:9 ~lots:3;
  discard w;
  assert (wanted w Buy = 3 && unsent w = 1);
  update w ~limit:no_limit;
  let a = expect w New Buy 9 3 in
  assert (expect w Cancel Buy 9 0 = a && unsent w = 0)

let () =
  let w = create () in
  want w Buy ~price:9 ~lots:3;
  discard w;
  quote w [9, 3] [10, 4];
  ignore (expect w New Buy 9 3 : int);
  ignore (expect w New Sell 10 4 : int);
  want w Sell ~price:11 ~lots:2;
  discard w;
  quote w [9, 3] [10, 4];
  assert (unsent w = 0 && wanted w Buy = 3 && wanted w Sell = 4)

let () =
  let w = create () in
  want w Sell ~price:12 ~lots:max_int;
  invalid "want" (fun () -> want w Sell ~price:11 ~lots:1);
  discard w;
  quote w [] [11, 2];
  ignore (expect w New Sell 11 2 : int);
  assert (unsent w = 0 && wanted w Sell = 2)

(* Each of these changes what the same request must send next. *)
let repeat report action price total =
  let w = create () in
  quote w [9, 3] [];
  let a = expect w New Buy 9 3 in
  report w a;
  quote w [9, 3] [];
  let id = expect w action Buy price total in
  assert (unsent w = 0 && wanted_at w Buy ~price:9 = 3);
  if action <> New then assert (id = a)

let () =
  repeat (fun w a -> filled w a ~price:9 ~lots:1) New 9 1;
  repeat rejected New 9 3;
  repeat (fun w a -> found w a ~price:8 ~left:3) Move 9 3;
  repeat closed New 9 3;
  repeat (fun w a -> dropped w a ~lots:2) New 9 2;
  repeat (fun w a -> accepted w a ~price:8 ~left:3) Move 9 3;
  repeat (fun w a -> accepted w a ~price:9 ~left:4) Reduce 9 3;
  repeat (fun w a ->
      change w a ~price:8 ~lots:3;
      assert (expect w Move Buy 8 3 = a)) Move 9 3

let () =
  let w = create () in
  quote w [9, 3] [];
  ignore (expect w New Buy 9 3 : int);
  let b = rest w Sell 11 1 in
  quote w [9, 3] [];
  assert (expect w Cancel Sell 11 0 = b);
  discard w;
  quote w [] [];
  ignore (expect w Cancel Buy 9 0 : int)

(* An ordinary acknowledgement can free room for a previously cut order. *)
let () =
  let w = create () in
  quote ~limit:3 w [9, 3] [];
  let a = expect w New Buy 9 3 in
  accepted w a ~price:9 ~left:3;
  quote ~limit:3 w [9, 3] [];
  assert (unsent w = 0);
  quote ~limit:2 w [9, 3] [];
  assert (expect w Reduce Buy 9 2 = a);
  accepted w a ~price:9 ~left:2;
  quote ~limit:3 w [9, 1; 8, 2] [];
  assert (expect w Reduce Buy 9 1 = a);
  ignore (expect w New Buy 8 1 : int);
  accepted w a ~price:9 ~left:1;
  quote ~limit:3 w [9, 1; 8, 2] [];
  ignore (expect w New Buy 8 1 : int);
  assert (unsent w = 0 && could_buy w = 3)

(* A prefix matches in every call, but leaving off the last price cancels it. *)
let () =
  let w = create () in
  quote w [9, 3; 8, 1] [10, 4; 11, 2];
  ignore (expect w New Buy 9 3 : int);
  let b = expect w New Buy 8 1 in
  ignore (expect w New Sell 10 4 : int);
  let a = expect w New Sell 11 2 in
  quote w [9, 3] [10, 4; 11, 2];
  assert (expect w Cancel Buy 8 0 = b);
  quote w [9, 3] [10, 4];
  assert (expect w Cancel Sell 11 0 = a && unsent w = 0)

(* Leave a message at the head while the ring wraps and compacts. *)
let () =
  let w = create () in
  let a = place w Buy ~price:9 ~lots:1 in
  let b = place w Sell ~price:12 ~lots:3 in
  for i = 1 to 100 do
    change w b ~price:13 ~lots:i;
    found w b ~price:12 ~left:3;
    let c = place w Buy ~price:8 ~lots:i in
    closed w c;
    assert (unsent w = 1)
  done;
  let d = place w Buy ~price:7 ~lots:1 in
  change w b ~price:11 ~lots:3;
  assert (expect w New Buy 9 1 = a);
  assert (expect w New Buy 7 1 = d);
  assert (expect w Move Sell 11 3 = b && unsent w = 0)
