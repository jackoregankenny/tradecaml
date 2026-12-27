open Hindsight

type order = { id : int; side : side; price : int; born : int; mutable qty : int }

type event =
  | Add of side * int * int
  | Cancel of int
  | Reduce of int * int
  | Replace of int * int * int
  | Auction of int
  | Allot of side * int * int

type seen = { number : int; time : int; bid : int; ask : int }

let better side a b = match side with Buy -> a > b | Sell -> a < b
let other = function Buy -> Sell | Sell -> Buy
let empty = function Buy -> min_int | Sell -> max_int
let find book id = List.find (fun m -> m.id = id) !book
let drop book id = book := List.filter (fun m -> m.id <> id) !book

(* Our orders have decreasing negative ids. At equal birth times the
   recorded order was there first, then ours in the order sent. *)
let queue book side =
  let priority a b =
    if a.price <> b.price then (if better side a.price b.price then -1 else 1)
    else if a.born <> b.born then Int.compare a.born b.born
    else Int.compare b.id a.id
  in
  List.sort priority (List.filter (fun m -> m.side = side) !book)

let public book side = List.filter (fun m -> m.id >= 0) (queue book side)

let best book side =
  match public book side with [] -> empty side | m :: _ -> m.price

let showing book side price =
  List.fold_left (fun n m ->
      if m.id >= 0 && m.side = side && m.price = price then n + m.qty else n) 0 !book

(* Play only the public orders. The simulator tries the same incoming
   volume on a queue including its own orders before calling this. *)
let step ?record book born event =
  let resize m by =
    Option.iter (fun h -> resized h ~side:m.side ~price:m.price ~by) record;
    m.qty <- m.qty + by
  in
  let trade report m lots =
    Option.iter (fun h -> report h ~side:m.side ~price:m.price ~born:m.born ~lots) record;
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
    let left = sweep executed makers lots in
    if left > 0 then begin
      let m = { id; side; price; born; qty = 0 } in
      Option.iter (fun h -> rested h ~side ~price ~lots:left) record;
      resize m left;
      book := m :: !book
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
   | Auction price ->
       Option.iter (fun h -> crossed h ~price) record;
       List.iter (fun m ->
           if m.id >= 0 && better m.side m.price price then trade executed m m.qty) !book
   | Allot (side, p, q) ->
       let at_price = List.filter (fun m -> m.price = p) (public book side) in
       let left = sweep allotted at_price q in
       assert (left = 0));
  book := List.filter (fun m -> m.qty > 0) !book

let replay events =
  let book = ref [] and h = create () in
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

let generate seed =
  let rng = Random.State.make [| seed |] and book = ref [] and time = ref (-10) in
  let draw n = Random.State.int rng n in
  let allot = ref None in
  let next () =
    let p = draw 9 - 4 and qty = 1 + draw 9 and side = if draw 2 = 0 then Buy else Sell in
    match draw 24 with
    | 0 | 1 ->
        let p = if !book = [] then p else (List.nth !book (draw (List.length !book))).price in
        List.iter (fun side ->
            let lots = showing book side p in
            if lots > 0 then allot := Some (Allot (side, p, 1 + draw lots))) [Buy; Sell];
        Auction p
    | k when k < 9 && !book <> [] ->
        let m = List.nth !book (draw (List.length !book)) in
        if k <= 3 then Cancel m.id
        else if k <= 5 && m.qty > 1 then Reduce (m.id, 1 + draw (m.qty - 1))
        else if k <= 6 || p = m.price then Replace (m.id, m.price, m.qty + qty)
        else Replace (m.id, p, qty)
    | 9 | 10 -> Add (side, (match side with Buy -> 5 | Sell -> -5), 10 + qty)
    | 11 | 12 | 13 | 14 -> Add (side, (match side with Buy -> -abs p | Sell -> abs p), qty)
    | _ -> Add (side, p, qty)
  in
  Array.init (30 + draw 50) (fun e ->
      let event = match !allot with Some a -> allot := None; a | None -> next () in
      step book e event;
      time := !time + draw 4;
      !time, event)
