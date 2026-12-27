open Hindsight

type order = { id : int; side : side; price : int; born : int; mutable qty : int }

type event =
  | Add of side * int * int
  | Cancel of int
  | Reduce of int * int
  | Replace of int * int * int
  | Halt | Reopen
  | Batch of side * (int * int) list
  | Auction of int
  | Allot of side * int * int

type seen = { number : int; time : int; bid : int; ask : int }

let better side a b = match side with Buy -> a > b | Sell -> a < b
let other = function Buy -> Sell | Sell -> Buy
let empty = function Buy -> min_int | Sell -> max_int

type book = { mutable orders : order list; mutable halted : bool }
let create_book () = { orders = []; halted = false }
let find book id = List.find (fun m -> m.id = id) book.orders
let drop book id = book.orders <- List.filter (fun m -> m.id <> id) book.orders

(* Our orders have decreasing negative ids. At equal birth times the
   recorded order was there first, then ours in the order sent. *)
let priority a b =
  if a.price <> b.price then (if better a.side a.price b.price then -1 else 1)
  else if a.born <> b.born then Int.compare a.born b.born
  else Int.compare b.id a.id

let queue book side =
  List.sort priority (List.filter (fun m -> m.side = side) book.orders)

let public book side = List.filter (fun m -> m.id >= 0) (queue book side)

let best book side =
  if book.halted then empty side else
  match public book side with [] -> empty side | m :: _ -> m.price

let showing book side price =
  List.fold_left (fun n m ->
      if m.id >= 0 && m.side = side && m.price = price then n + m.qty else n) 0 book.orders

(* Replay the public orders. Tell the simulator who traded and what rested. *)
let step ?record ?(traded = fun _ _ -> ()) ?(rest = fun _ _ _ -> ()) book born event =
  let offer side price lots =
    if not book.halted then begin
      rest side price lots;
      Option.iter (fun h -> rested h ~side ~price ~lots) record
    end
  in
  let resize m by =
    Option.iter (fun h -> resized h ~side:m.side ~price:m.price ~by) record;
    m.qty <- m.qty + by
  in
  let trade report m lots =
    Option.iter (fun h -> report h ~side:m.side ~price:m.price ~born:m.born ~lots) record;
    traded m lots;
    resize m (-lots)
  in
  let sweep report orders lots =
    let left = ref lots in
    List.iter (fun m ->
        if !left > 0 then begin
          let n = min !left m.qty in
          trade report m n;
          left := !left - n
        end) orders;
    !left
  in
  let enter id side price lots =
    let makers = List.filter (fun m -> not (better side m.price price)) (public book (other side)) in
    let left = if book.halted then lots else sweep executed makers lots in
    if left > 0 then begin
      let m = { id; side; price; born; qty = 0 } in
      offer side price left;
      resize m left;
      book.orders <- m :: book.orders
    end
  in
  let remove id =
    let m = find book id in
    resize m (-m.qty);
    drop book id;
    m.side
  in
  (match event with
   | Add (side, p, q) -> enter born side p q
   | Cancel id -> ignore (remove id : side)
   | Reduce (id, q) ->
       let m = find book id in
       assert (0 < q && q < m.qty);
       resize m (q - m.qty)
   | Replace (id, p, q) -> enter id (remove id) p q
   | Halt -> book.halted <- true
   | Reopen ->
       book.halted <- false;
       List.iter (fun side ->
           public book side |> List.map (fun m -> m.price) |> List.sort_uniq Int.compare
           |> List.iter (fun p -> offer side p (showing book side p))) [Buy; Sell]
   | Batch (s, levels) ->
       (* Ordinary adds use the event number. Number batches from the other end. *)
       List.iteri (fun i (p, q) -> enter (max_int - 3 * born - i) s p q) levels
   | Auction price ->
       Option.iter (fun h -> crossed h ~price) record;
       List.iter (fun m ->
           if m.id >= 0 && better m.side m.price price then trade executed m m.qty) book.orders
   | Allot (side, p, q) ->
       let at_price = List.filter (fun m -> m.price = p) (public book side) in
       let left = sweep allotted at_price q in
       assert (left = 0));
  book.orders <- List.filter (fun m -> m.qty > 0) book.orders

let replay events =
  let book = create_book () and h = create () in
  let r = Blind.Recorder.create h in
  let data = Array.map (fun (time, event) ->
      let number = begin_event h in
      step ~record:h book number event;
      let bid = best book Buy and ask = best book Sell in
      touch h ~bid ~ask;
      let seen = { number; time; bid; ask } in
      Blind.Recorder.see r ~time seen;
      seen) events
  in
  r, data

let generate ?length seed =
  let rng = Random.State.make [| seed |] and book = create_book () and time = ref (-10) in
  let draw n = Random.State.int rng n in
  let allot = ref None in
  let next () =
    let p = draw 9 - 4 and qty = 1 + draw 9 and side = if draw 2 = 0 then Buy else Sell in
    let batch () =
      let base = match side with Buy -> -7 | Sell -> 7 in
      let level i = base + i, 1 + draw 5 in
      let x = level (-1) and y = level 0 and z = level 1 in
      let levels = match draw 6 with
        | 0 -> [x; y; z] | 1 -> [x; z; y] | 2 -> [y; x; z]
        | 3 -> [y; z; x] | 4 -> [z; x; y] | _ -> [z; y; x]
      in
      Batch (side, levels)
    in
    if book.halted then (if draw 3 = 0 then batch () else Reopen)
    else match draw 27 with
    | 24 -> Halt
    | 25 | 26 -> batch ()
    | 0 | 1 ->
        let p = if book.orders = [] then p else (List.nth book.orders (draw (List.length book.orders))).price in
        List.iter (fun side ->
            let lots = showing book side p in
            if lots > 0 then allot := Some (Allot (side, p, 1 + draw lots))) [Buy; Sell];
        Auction p
    | k when k < 9 && book.orders <> [] ->
        let m = List.nth book.orders (draw (List.length book.orders)) in
        if k <= 3 then Cancel m.id
        else if k <= 5 && m.qty > 1 then Reduce (m.id, 1 + draw (m.qty - 1))
        else if k <= 6 || p = m.price then Replace (m.id, m.price, m.qty + qty)
        else Replace (m.id, p, qty)
    | 9 | 10 -> Add (side, (match side with Buy -> 5 | Sell -> -5), 10 + qty)
    | 11 | 12 | 13 | 14 -> Add (side, (match side with Buy -> -abs p | Sell -> abs p), qty)
    | _ -> Add (side, p, qty)
  in
  let short = 30 + draw 50 in
  Array.init (Option.value length ~default:short) (fun e ->
      let event = match !allot with Some a -> allot := None; a | None -> next () in
      step book e event;
      time := !time + draw 4;
      !time, event)
