open Hindsight

type order = { id : int; side : side; price : int; born : int; mutable qty : int }

type event =
  | Add of side * int * int
  | Cancel of int
  | Replace of int * int * int
  | Auction of int

type seen = { number : int; time : int; bid : int; ask : int }

let scale = 1_000_000
let better side a b = match side with Buy -> a > b | Sell -> a < b
let drop book id = book := List.filter (fun m -> m.id <> id) !book

(* Negative ids are one-unit strategy orders. They consume no market volume
   and do not appear in the touch. *)
let best book side =
  let empty = match side with Buy -> min_int | Sell -> max_int in
  List.fold_left (fun p (m : order) ->
      if m.id >= 0 && m.side = side && better side m.price p then m.price else p) empty !book

let step ?record ?(fill = fun _ -> assert false) book born event =
  let remove m =
    Option.iter (fun h -> resized h ~side:m.side ~price:m.price ~by:(-m.qty)) record;
    drop book m.id
  in
  let trade m qty =
    if m.id < 0 then fill m
    else Option.iter (fun h ->
        executed h ~side:m.side ~price:m.price ~born:m.born ~lots:qty;
        resized h ~side:m.side ~price:m.price ~by:(-qty)) record;
    m.qty <- m.qty - qty
  in
  let enter id side price lots =
    let eligible (m : order) = m.side <> side && not (better side m.price price) in
    let priority (a : order) (b : order) =
      if a.price <> b.price then (if better a.side a.price b.price then -1 else 1)
      else if a.born <> b.born then Int.compare a.born b.born
      else Int.compare b.id a.id
    in
    let left = ref (lots * scale) in
    List.iter (fun m ->
        if !left > 0 then begin
          let qty = min !left m.qty in
          trade m qty;
          if m.id >= 0 then left := !left - qty
        end) (List.sort priority (List.filter eligible !book));
    if !left > 0 then begin
      Option.iter (fun h ->
          rested h ~side ~price ~lots:!left;
          resized h ~side ~price ~by:!left) record;
      book := { id; side; price; born; qty = !left } :: !book
    end
  in
  (match event with
   | Add (side, p, q) -> enter born side p q
   | Cancel id -> remove (List.find (fun m -> m.id = id) !book)
   | Replace (id, p, q) ->
       let m = List.find (fun m -> m.id = id) !book in
       remove m;
       enter id m.side p q
   | Auction price ->
       List.iter (fun (m : order) ->
           if better m.side m.price price then trade m m.qty) !book;
       Option.iter (fun h -> crossed h ~price) record);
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
  Array.init (2 + draw 60) (fun e ->
      let p = draw 9 - 4 and qty = 1 + draw 7 and side = if draw 2 = 0 then Buy else Sell in
      let event =
        match draw 20 with
        | 0 | 1 -> Auction p
        | (2 | 3 | 4 | 5 | 6 | 7) as k when !book <> [] ->
            let m = List.nth !book (draw (List.length !book)) in
            if k <= 4 then Cancel m.id
            else if k = 5 || p = m.price then Replace (m.id, m.price, m.qty / scale + 1)
            else Replace (m.id, p, qty)
        | 8 -> Add (side, (match side with Buy -> 4 | Sell -> -4), 20)
        | _ -> Add (side, p, qty)
      in
      step book e event;
      time := !time + draw 4;
      !time, event)
