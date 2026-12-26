(* Replay a day from scratch with a real, one-unit order for every
   placement. Only the matching engine decides whether that order trades. *)
open Tradecaml
open Hindsight

type order = { id : int; side : side; price : int; born : int; mutable qty : int }

type event =
  | Add of side * int * int
  | Cancel of int
  | Replace of int * int * int
  | Auction of int

let scale = 1_000_000
let ghost = -1
exception Filled

let better side a b = match side with Buy -> a > b | Sell -> a < b
let other = function Buy -> Sell | Sell -> Buy
let drop book id = book := List.filter (fun m -> m.id <> id) !book

let trade record m qty =
  if m.id = ghost then raise Filled;
  Option.iter (fun h -> executed h ~side:m.side ~price:m.price ~born:m.born) record;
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
        if id = ghost then raise Filled;
        trade record m q;
        left := !left - q
      end) makers;
  book := List.filter (fun m -> m.qty > 0) !book;
  if !left > 0 then begin
    Option.iter (fun h -> rested h ~side ~price) record;
    book := { id; side; price; born; qty = !left } :: !book
  end

let step book record e = function
  | Add (side, p, q) -> enter book record e e side p (q * scale)
  | Cancel id -> drop book id
  | Replace (id, p, q) ->
      let m = List.find (fun m -> m.id = id) !book in
      drop book id;
      enter book record e id m.side p (q * scale)
  | Auction price ->
      (* External auction volume clears all strictly better orders.
         There is no allocation to orders at the clearing price. *)
      List.iter (fun m -> if better m.side m.price price then trade record m m.qty) !book;
      book := List.filter (fun m -> m.qty > 0) !book;
      Option.iter (fun h -> crossed h ~price) record

let truth log at side price =
  let book = ref [] and current = ref 0 in
  try
    Array.iteri (fun e event ->
        current := e;
        step book None e event;
        if e = at then enter book None e ghost side price 1) log;
    never
  with Filled -> if !current = at then marketable else !current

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
            else if k = 4 || p = m.price then Replace (m.id, m.price, m.qty / scale + 1)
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
        let born, _ = Hashtbl.find births (Lob.trade_maker book i) in
        executed h ~side:(other side) ~price:(Lob.trade_price book i) ~born
      done;
      if Lob.resting book id > 0 then begin
        Hashtbl.replace births id (e, side);
        rested h ~side ~price
      end
    in
    (match event with
     | Add (side, price, qty) ->
         let direction = match side with Buy -> Lob.Buy | Sell -> Lob.Sell in
         ignore (Lob.limit book ~id:e ~side:direction ~price ~qty ~tif:Day : int);
         report e side price
     | Replace (id, price, qty) ->
         let _, side = Hashtbl.find births id in
         ignore (Lob.amend book ~id ~price ~qty : int);
         report id side price
     | Cancel id -> assert (Lob.cancel book ~id)
     | Auction _ -> assert false);
    touch h ~bid:(Lob.best_bid book) ~ask:(Lob.best_ask book)

let low = -6
let height = 13

let check_day seed log producer =
  let n = Array.length log and h = create () in
  let record = producer h in
  let answers side = Array.init height (fun y -> Array.init n (fun at -> truth log at side (low + y))) in
  let buys = answers Buy and sells = answers Sell in
  let check e ats side expected =
    let w = Array.length ats in
    let dst = Array.make (w * height + 1) (-42) in
    raster h ~side ~ats ~low ~height ~dst;
    assert (dst.(w * height) = -42);
    for y = 0 to height - 1 do
      let price = low + y in
      Array.iteri (fun x at ->
          (* Stopping a replay at e simply hides its first trade if later. *)
          let first = expected.(y).(at) in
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
      let grid ats = check e ats Buy buys; check e ats Sell sells in
      grid (Array.init (e + 1) Fun.id);
      grid [| e / 4; e / 3; e / 3; e / 2 |]) log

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
  invalid (fun () -> rested h ~side:Buy ~price:3);
  invalid (fun () -> executed h ~side:Sell ~price:3 ~born:0);
  invalid (fun () -> crossed h ~price:0);
  invalid (fun () -> allotted h ~side:Sell ~price:3 ~born:0);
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
  invalid (fun () -> executed h ~side:Buy ~price:lo ~born:(e + 1));
  invalid (fun () -> executed h ~side:Sell ~price:hi ~born:(-1));
  List.iter (fun price ->
      invalid (fun () -> crossed h ~price);
      invalid (fun () -> rested h ~side:Sell ~price);
      invalid (fun () -> executed h ~side:Buy ~price ~born:0)) [min_int; max_int];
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
  rested h ~side:Sell ~price:lo;
  rested h ~side:Buy ~price:hi;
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
  rested h ~side:Sell ~price:4;
  touch h ~bid:min_int ~ask:4;
  let newer = begin_event h in
  rested h ~side:Sell ~price:4;
  touch h ~bid:min_int ~ask:4;
  let print = begin_event h in
  executed h ~side:Sell ~price:4 ~born:newer;
  crossed h ~price:4;
  executed h ~side:Sell ~price:4 ~born:older;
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
    executed h ~side:Buy ~price:(tick i) ~born:e;
    executed h ~side:Buy ~price:0 ~born:(e - 1);
    executed h ~side:Buy ~price:0 ~born:e;
    executed h ~side:Buy ~price:0 ~born:first;
    close ()
  done;
  for at = 0 to 511 do
    assert (fill h ~at ~side:Buy ~price:0 = at + 1)
  done;
  (* Grow again with no reach through the distinct prices. *)
  let h = create () in
  for i = 0 to 512 do
    let e = begin_event h in
    executed h ~side:Buy ~price:(tick i) ~born:e;
    touch h ~bid:0 ~ask:100_000
  done;
  for i = 1 to 512 do
    assert (fill h ~at:(i - 1) ~side:Buy ~price:(tick i) = i);
    assert (fill h ~at:i ~side:Buy ~price:(tick i) = never)
  done

let () =
  for seed = 1 to 300 do check_day seed (day seed ~auctions:true) record_list done;
  for seed = 301 to 400 do check_day seed (day seed ~auctions:false) record_lob done;
  boundaries ();
  auction_queue ();
  growth ()
