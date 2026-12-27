(* A ghost takes what it meets in the matching engine, without using up
   any of the market's volume. Only its own remaining size changes. *)
open Tradecaml
open Hindsight

type order = { id : int; side : side; price : int; born : int; mutable qty : int }

type event =
  | Add of side * int * int
  | Cancel of int
  | Replace of int * int * int
  | Auction of int

let ghost = -1

let better side a b = match side with Buy -> a > b | Sell -> a < b
let other = function Buy -> Sell | Sell -> Buy
let drop book record m =
  Option.iter (fun h -> resized h ~side:m.side ~price:m.price ~by:(-m.qty)) record;
  book := List.filter (fun o -> o.id <> m.id) !book

let trade record m qty =
  Option.iter (fun h ->
      executed h ~side:m.side ~price:m.price ~born:m.born ~lots:qty;
      resized h ~side:m.side ~price:m.price ~by:(-qty)) record;
  m.qty <- m.qty - qty

let enter book record born id side price qty =
  let eligible m = m.side <> side && not (better side m.price price) in
  let priority a b =
    if a.price <> b.price then (if better a.side a.price b.price then -1 else 1)
    else if a.born <> b.born then Int.compare a.born b.born
    (* The ghost joins after the real order from the same event. *)
    else Int.compare b.id a.id
  in
  let makers = List.sort priority (List.filter eligible !book) and left = ref qty in
  List.iter (fun m ->
      if !left > 0 then begin
        let q = Int.min !left m.qty in
        if id <> ghost then trade record m q;
        if m.id <> ghost then left := !left - q
      end) makers;
  book := List.filter (fun m -> m.qty > 0) !book;
  if !left > 0 then begin
    Option.iter (fun h ->
        rested h ~side ~price ~lots:!left;
        resized h ~side ~price ~by:!left) record;
    book := { id; side; price; born; qty = !left } :: !book
  end

let step book record e = function
  | Add (side, p, q) -> enter book record e e side p q
  | Cancel id -> drop book record (List.find (fun m -> m.id = id) !book)
  | Replace (id, p, q) ->
      let m = List.find (fun m -> m.id = id) !book in
      drop book record m;
      enter book record e id m.side p q
  | Auction price ->
      (* External auction volume clears all strictly better orders.
         There is no allocation to orders at the clearing price. *)
      List.iter (fun m -> if better m.side m.price price then trade record m m.qty) !book;
      book := List.filter (fun m -> m.qty > 0) !book;
      Option.iter (fun h -> crossed h ~price) record

let snapshot book = List.map (fun m -> { m with qty = m.qty }) book

let truth log initial at side price lots =
  let book = ref (snapshot initial) and left = ref lots and fills = ref [] in
  for e = at to Array.length log - 1 do
    if !left > 0 then begin
      if e = at then enter book None e ghost side price lots
      else step book None e log.(e);
      let remaining = match List.find_opt (fun m -> m.id = ghost) !book with None -> 0 | Some m -> m.qty in
      if remaining < !left then fills := (e, !left - remaining) :: !fills;
      left := remaining
    end
  done;
  List.rev !fills

let day seed ~auctions =
  let rng = Random.State.make [| seed |] and book = ref [] in
  let draw n = Random.State.int rng n in
  Array.init 48 (fun e ->
      let p = draw 9 - 4 and qty = 1 + draw 7 and side = if draw 2 = 0 then Buy else Sell in
      let event =
        match draw 20 with
        | 0 when auctions -> Auction p
        | (1 | 2 | 3 | 4 | 5 | 6) as k when !book <> [] ->
            let m = List.nth !book (draw (List.length !book)) in
            if k <= 3 then Cancel m.id
            else if k = 4 || p = m.price then Replace (m.id, m.price, m.qty + 1)
            else Replace (m.id, p, qty)
        | 7 -> Add (side, (match side with Buy -> 4 | Sell -> -4), 20)
        | _ -> Add (side, p, qty)
      in
      step book None e event;
      event)

let record_list h =
  let book = ref [] in
  fun e event ->
    step book (Some h) e event;
    let best side empty =
      List.fold_left (fun p m -> if m.side = side && better side m.price p then m.price else p) empty !book
    in
    touch h ~bid:(best Buy min_int) ~ask:(best Sell max_int)

(* A second producer, using just the public trade buffer, live sizes and
   quotes from Lob. Replacements in these logs always lose priority. *)
let record_lob h =
  let book = Lob.create ~orders:1 () and births = Hashtbl.create 16 in
  fun e event ->
    Lob.clear_trades book;
    let report id side price =
      for i = 0 to Lob.trades book - 1 do
        let born, _, _ = Hashtbl.find births (Lob.trade_maker book i) in
        let side = other side and price = Lob.trade_price book i and lots = Lob.trade_qty book i in
        executed h ~side ~price ~born ~lots;
        resized h ~side ~price ~by:(-lots)
      done;
      if Lob.resting book id > 0 then begin
        let lots = Lob.resting book id in
        Hashtbl.replace births id (e, side, price);
        rested h ~side ~price ~lots;
        resized h ~side ~price ~by:lots
      end
    in
    let remove id =
      let _, side, price = Hashtbl.find births id in
      resized h ~side ~price ~by:(-Lob.resting book id);
      side
    in
    (match event with
     | Add (side, price, qty) ->
         let direction = match side with Buy -> Lob.Buy | Sell -> Lob.Sell in
         ignore (Lob.limit book ~id:e ~side:direction ~price ~qty ~tif:Day : int);
         report e side price
     | Replace (id, price, qty) ->
         let side = remove id in
         ignore (Lob.amend book ~id ~price ~qty : int);
         report id side price
     | Cancel id -> ignore (remove id); assert (Lob.cancel book ~id)
     | Auction _ -> assert false);
    touch h ~bid:(Lob.best_bid book) ~ask:(Lob.best_ask book)

let low = -6
let height = 13

let check_book h book at side price =
  let lots = ref 0 and worse = ref (if side = Buy then min_int else max_int) in
  List.iter (fun m ->
      if m.side = side then
        if m.price = price then lots := !lots + m.qty
        else if better side price m.price && better side m.price !worse then worse := m.price) book;
  assert (size h ~at ~side ~price = !lots);
  assert (fewest h ~from:at ~until:at ~side ~price = !lots);
  assert (next h ~at ~side ~price = !worse)

let check_fills h stop at side price lots expected =
  let rec walk after left fills =
    if left > 0 then begin
      let event = fill_after h ~at ~after ~side ~price in
      match fills with
      | (e, qty) :: rest when e <= stop ->
          assert (event = e);
          let taken = Int.min left (fill_lots h ~at ~event ~side ~price) in
          assert (taken = qty);
          walk e (left - taken) rest
      | _ -> assert (event = never)
    end
  in
  let rec take p left =
    if left = 0 || better side p price then left
    else
      let left = left - Int.min left (size h ~at ~side:(other side) ~price:p) in
      take (next h ~at ~side:(other side) ~price:p) left
  in
  let left = take (best h ~at ~side:(other side)) lots in
  match expected with
  | (e, qty) :: rest when e = at -> assert (lots - left = qty); walk at left rest
  | _ -> assert (left = lots); walk at left expected

let check_day seed log producer =
  let n = Array.length log and h = create () in
  let record = producer h and book = ref [] in
  let books = Array.mapi (fun e event -> step book None e event; snapshot !book) log in
  let answers side =
    Array.init height (fun y -> Array.init n (fun at ->
        List.map (fun lots -> lots, truth log books.(at) at side (low + y) lots) [1; 8; max_int]))
  in
  let buys = answers Buy and sells = answers Sell in
  let check_fewest e side price =
    let least = ref max_int in
    for from = e downto 0 do
      least := Int.min !least (size h ~at:from ~side ~price);
      assert (fewest h ~from ~until:e ~side ~price = !least)
    done
  in
  let check e ~paths ats side expected =
    let w = Array.length ats in
    let dst = Array.make (w * height + 1) (-42) in
    raster h ~side ~ats ~low ~height ~dst;
    assert (dst.(w * height) = -42);
    for y = 0 to height - 1 do
      let price = low + y in
      if paths then check_fewest e side price;
      Array.iteri (fun x at ->
          let answers = expected.(y).(at) in
          if paths then begin
            check_book h books.(at) at side price;
            List.iter (fun (lots, path) -> check_fills h e at side price lots path) answers
          end;
          let first = match snd (List.hd answers) with
            | [] -> never
            | (f, _) :: _ -> if f = at then marketable else f
          in
          let want = if first > e then never else first in
          let got = fill h ~at ~side ~price and cell = dst.(y * w + x) in
          if want <> got || want <> cell then
            Printf.ksprintf failwith "seed %d through %d at %d %s %d: truth %d fill %d raster %d"
              seed e at (match side with Buy -> "buy" | Sell -> "sell") price want got cell)
        ats
    done
  in
  Array.iteri (fun e event ->
      let i = begin_event h in
      assert (i = e);
      record e event;
      let grid ~paths ats = check e ~paths ats Buy buys; check e ~paths ats Sell sells in
      grid ~paths:true (Array.init (e + 1) Fun.id);
      grid ~paths:false [| e / 4; e / 3; e / 3; e / 2 |]) log

let invalid f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> failwith "expected Invalid_argument"

let boundaries () =
  let h = create () in
  let finish () = touch h ~bid:min_int ~ask:max_int in
  let buy at price = fill h ~at ~side:Buy ~price in
  let grid ats height low dst = raster h ~side:Sell ~ats ~low ~height ~dst in
  assert (length h = 0);
  invalid (fun () -> buy 0 0);
  invalid (fun () -> rested h ~lots:1 ~side:Buy ~price:3);
  invalid (fun () -> executed h ~lots:1 ~side:Sell ~price:3 ~born:0);
  invalid (fun () -> crossed h ~price:0);
  invalid (fun () -> allotted h ~lots:1 ~side:Sell ~price:3 ~born:0);
  invalid finish;
  grid [||] 4 0 [||];
  let at = begin_event h in
  invalid (fun () -> length h);
  invalid (fun () -> begin_event h);
  invalid (fun () -> touch h ~bid:2 ~ask:2);
  invalid (fun () -> touch h ~bid:3 ~ask:2);
  finish ();
  assert (length h = 1);
  invalid finish;
  let lo = min_int + 1 and hi = max_int - 1 in
  assert (buy at hi = never && fill h ~at ~side:Sell ~price:lo = never);
  let e = begin_event h in
  invalid (fun () -> buy at 0);
  invalid (fun () -> grid [| 0 |] 1 0 [| 0 |]);
  invalid (fun () -> executed h ~lots:1 ~side:Buy ~price:lo ~born:(e + 1));
  invalid (fun () -> executed h ~lots:1 ~side:Sell ~price:hi ~born:(-1));
  List.iter (fun price ->
      invalid (fun () -> crossed h ~price);
      invalid (fun () -> rested h ~lots:1 ~side:Sell ~price);
      invalid (fun () -> executed h ~lots:1 ~side:Buy ~price ~born:0)) [min_int; max_int];
  finish ();
  assert (buy at hi = never && fill h ~at ~side:Sell ~price:lo = never);
  List.iter (fun price -> invalid (fun () -> buy at price)) [min_int; max_int];
  List.iter (fun i -> invalid (fun () -> buy i 0)) [-1; 2; max_int];
  let dst = Array.make 4 77 in
  List.iter (fun ats -> invalid (fun () -> grid ats 1 0 dst)) [[| 1; 0 |]; [| 0; 2 |]; [| -1 |]];
  let ats = [| 0; 1 |] in
  invalid (fun () -> grid ats 1 0 ats);
  invalid (fun () -> grid ats 3 0 dst);
  invalid (fun () -> grid ats 2 hi dst);
  invalid (fun () -> grid ats 1 min_int dst);
  invalid (fun () -> grid ats max_int lo dst);
  invalid (fun () -> grid ats (-1) 0 dst);
  grid ats 0 0 dst;
  assert (dst = Array.make 4 77 && ats = [| 0; 1 |]);
  let auction = begin_event h in
  crossed h ~price:lo;
  crossed h ~price:hi;
  finish ();
  assert (buy at lo = never && buy at hi = auction);
  assert (fill h ~at ~side:Sell ~price:hi = never && fill h ~at ~side:Sell ~price:lo = auction);
  let rest = begin_event h in
  rested h ~lots:1 ~side:Sell ~price:lo;
  rested h ~lots:1 ~side:Buy ~price:hi;
  finish ();
  assert (buy at lo = rest && fill h ~at ~side:Sell ~price:hi = rest);
  grid ats 1 hi dst;
  assert (dst.(0) = rest && dst.(1) = rest)

(* Several reports in arbitrary order, including a
   partial execution at the clearing tick. *)
let auction_queue () =
  let h = create () in
  let at = begin_event h in
  touch h ~bid:min_int ~ask:max_int;
  let older = begin_event h in
  rested h ~lots:1 ~side:Sell ~price:4;
  touch h ~bid:min_int ~ask:4;
  let newer = begin_event h in
  rested h ~lots:1 ~side:Sell ~price:4;
  touch h ~bid:min_int ~ask:4;
  let print = begin_event h in
  executed h ~lots:1 ~side:Sell ~price:4 ~born:newer;
  crossed h ~price:4;
  executed h ~lots:1 ~side:Sell ~price:4 ~born:older;
  touch h ~bid:min_int ~ask:4;
  assert (fill h ~at ~side:Sell ~price:4 = print);
  assert (fill h ~at:older ~side:Sell ~price:4 = print);
  assert (fill h ~at:newer ~side:Sell ~price:4 = never);
  assert (fill h ~at:newer ~side:Sell ~price:3 = print);
  assert (fill h ~at:newer ~side:Sell ~price:5 = never)

let growth () =
  let h = create () in
  let close () = touch h ~bid:0 ~ask:100_000 in
  let tick i = i * 97 in
  let first = begin_event h in
  close ();
  for i = 1 to 512 do
    let e = begin_event h in
    executed h ~lots:1 ~side:Buy ~price:(tick i) ~born:e;
    executed h ~lots:1 ~side:Buy ~price:0 ~born:(e - 1);
    executed h ~lots:1 ~side:Buy ~price:0 ~born:e;
    executed h ~lots:1 ~side:Buy ~price:0 ~born:first;
    close ()
  done;
  for at = 0 to 511 do
    assert (fill h ~at ~side:Buy ~price:0 = at + 1)
  done;
  (* Grow again with no reach through the distinct prices. *)
  let h = create () in
  for i = 0 to 512 do
    let e = begin_event h in
    executed h ~lots:1 ~side:Buy ~price:(tick i) ~born:e;
    touch h ~bid:0 ~ask:100_000
  done;
  for i = 1 to 512 do
    assert (fill h ~at:(i - 1) ~side:Buy ~price:(tick i) = i);
    assert (fill h ~at:i ~side:Buy ~price:(tick i) = never)
  done

(* Repeated edits to the same level cannot grow its event tape. *)
let coalescing () =
  let h = create () in
  let at = begin_event h in
  let add () = resized h ~side:Sell ~price:4 ~by:1 in
  add ();
  let before = Gc.allocated_bytes () in
  for _ = 1 to 4096 do add () done;
  assert (Gc.allocated_bytes () -. before < 1024.);
  touch h ~bid:min_int ~ask:4;
  assert (size h ~at ~side:Sell ~price:4 = 4097)

let sizes () =
  let h = create () in
  let close () = touch h ~bid:min_int ~ask:max_int in
  let change by = resized h ~side:Sell ~price:4 ~by in
  invalid (fun () -> change 1);
  let at = begin_event h in
  invalid (fun () -> change min_int);
  change 0;
  change max_int;
  invalid (fun () -> change 1);
  invalid (fun () -> change min_int);
  change (-7);
  invalid (fun () -> resized h ~side:Buy ~price:max_int ~by:1);
  invalid (fun () -> executed h ~side:Buy ~price:4 ~born:0 ~lots:0);
  invalid (fun () -> allotted h ~side:Buy ~price:4 ~born:0 ~lots:min_int);
  invalid (fun () -> rested h ~side:Buy ~price:4 ~lots:(-1));
  close ();
  let born = begin_event h in
  invalid (fun () -> size h ~at ~side:Sell ~price:4);
  invalid (fun () -> next h ~at ~side:Sell ~price:4);
  invalid (fun () -> fill_after h ~at ~after:at ~side:Buy ~price:4);
  change (7 - max_int);
  invalid (fun () -> change (-1));
  close ();
  assert (size h ~at ~side:Sell ~price:4 = max_int - 7);
  assert (size h ~at:born ~side:Sell ~price:4 = 0);
  invalid (fun () -> next h ~at ~side:Buy ~price:min_int);
  invalid (fun () -> size h ~at:(-1) ~side:Sell ~price:4);
  invalid (fun () -> fewest h ~from:born ~until:at ~side:Sell ~price:4);
  invalid (fun () -> fewest h ~from:at ~until:2 ~side:Sell ~price:4);
  assert (fewest h ~from:at ~until:born ~side:Sell ~price:4 = 0);
  assert (fewest h ~from:at ~until:born ~side:Sell ~price:5 = 0);
  invalid (fun () -> fill_after h ~at:born ~after:at ~side:Buy ~price:4);
  invalid (fun () -> fill_after h ~at ~after:2 ~side:Buy ~price:4);
  invalid (fun () -> fill_lots h ~at ~event:at ~side:Buy ~price:4);
  invalid (fun () -> fill_lots h ~at ~event:2 ~side:Buy ~price:4);
  let trade = begin_event h in
  let execute born lots = executed h ~side:Buy ~price:4 ~born ~lots in
  execute at 9;
  execute trade 3;
  rested h ~side:Sell ~price:4 ~lots:11;
  execute born 5;
  allotted h ~side:Buy ~price:3 ~born ~lots:200;
  close ();
  let lots at event price = fill_lots h ~at ~side:Buy ~event ~price in
  assert (lots at trade 4 = 19 && lots born trade 4 = 14);
  assert (lots at trade 3 = 200 && lots at trade 5 = 28);
  let skipped = begin_event h in
  execute at 20;
  close ();
  let again = begin_event h in
  allotted h ~side:Buy ~price:4 ~born ~lots:17;
  close ();
  assert (lots at skipped 4 = 0 && lots at again 5 = 0);
  assert (fill_after h ~at ~after:trade ~side:Buy ~price:4 = again);
  assert (fill_after h ~at:born ~after:trade ~side:Buy ~price:4 = never);
  let last = begin_event h in
  execute trade (max_int - 2);
  execute trade 4;
  close ();
  assert (lots at last 4 = max_int);
  assert (fill_after h ~at:born ~after:trade ~side:Buy ~price:4 = last)

let rest_reports () =
  let h = create () in
  assert (sized h);
  let at = begin_event h in
  touch h ~bid:2 ~ask:4;
  assert (not (sized h));
  let event = begin_event h in
  resized h ~side:Buy ~price:2 ~by:3;
  resized h ~side:Sell ~price:4 ~by:7;
  rested h ~side:Sell ~price:4 ~lots:7;
  rested h ~side:Buy ~price:2 ~lots:3;
  executed h ~side:Buy ~price:2 ~born:0 ~lots:1;
  crossed h ~price:3;
  rested h ~side:Sell ~price:5 ~lots:2;
  touch h ~bid:2 ~ask:4;
  assert (sized h);
  let replacement = begin_event h in
  resized h ~side:Sell ~price:4 ~by:(-7);
  rested h ~side:Sell ~price:4 ~lots:7;
  resized h ~side:Sell ~price:4 ~by:7;
  touch h ~bid:2 ~ask:4;
  let rests event side price = rest_lots h ~event ~side ~price in
  assert (rests at Buy 4 = 0 && rests event Sell 2 = 3 && rests event Sell 3 = 0);
  assert (rests event Buy 3 = 0 && rests event Buy 4 = 7 && rests event Buy 5 = 9);
  assert (fill_lots h ~at ~event ~side:Buy ~price:5 = max_int);
  assert (rests replacement Buy 4 = 7);
  invalid (fun () -> rests (-1) Buy 4)

let () =
  rest_reports ();
  coalescing ();
  sizes ();
  boundaries ();
  auction_queue ();
  growth ();
  for seed = 1 to 300 do check_day seed (day seed ~auctions:true) record_list done;
  for seed = 301 to 400 do check_day seed (day seed ~auctions:false) record_lob done
