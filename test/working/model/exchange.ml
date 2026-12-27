open Working

type order = { id : int; side : side; price : int; left : int; traded : int }

type answer =
  | Accepted of int * int * int
  | Rejected of int
  | Filled of int * int * int
  | Dropped of int * int

(* After refusing a move, some exchanges put a later reduction at the price
   it names, as FIX does, and others leave the order where it is. *)
type t = {
  named : bool;
  mutable book : order list;
  mutable bought : int;
  mutable sold : int;
  mutable cash : int;
}

let create ~named = { named; book = []; bought = 0; sold = 0; cash = 0 }
let find x id = List.find_opt (fun o -> o.id = id) x.book
let position x = x.bought - x.sold

let rest x o =
  let others = List.filter (fun old -> old.id <> o.id) x.book in
  x.book <- if o.left = 0 then others else o :: others

let remove x o lots ~trade =
  let left = o.left - lots in
  if trade then begin
    let ticks = o.price * lots in
    (match o.side with
     | Buy -> x.bought <- x.bought + lots; x.cash <- x.cash - ticks
     | Sell -> x.sold <- x.sold + lots; x.cash <- x.cash + ticks);
    rest x { o with left; traded = o.traded + lots };
    Filled (o.id, o.price, lots)
  end else begin
    rest x { o with left };
    Dropped (o.id, lots)
  end

let receive x (id, action, side, price, total) ~refuse ~immediate =
  let accept o =
    rest x o;
    Some (Accepted (id, o.price, o.left))
  in
  match action, find x id with
  | New, Some _ -> failwith "reused id"
  | (Move | Reduce | Cancel), None -> None
  | _ when refuse -> Some (Rejected id)
  | New, None ->
      let o = { id; side; price; left = total; traded = 0 } in
      (match immediate with
       | None -> accept o
       | Some trade -> Some (remove x o 1 ~trade))
  | Cancel, Some o -> accept { o with left = 0 }
  | Move, Some o -> accept { o with price; left = max 0 (total - o.traded) }
  | Reduce, Some o ->
      let left = max 0 (total - o.traded) in
      accept (if x.named then { o with price; left } else { o with left = min left o.left })

(* Let all other messages fail and fill each order at its largest size.
   Only a New can put an absent order on the book. *)
let exposure x flight side =
  let largest o =
    Queue.fold (fun n (_, (id, action, _, _, total)) ->
        if o.id = id && (action = Move || x.named && action = Reduce) then max n (total - o.traded) else n)
      o.left flight
  in
  let resting = List.fold_left (fun n o ->
      if o.side = side then n + largest o else n) 0 x.book in
  Queue.fold (fun n (_, (id, action, s, price, total)) ->
      if action = New && s = side then
        n + largest { id; side; price; left = total; traded = 0 }
      else n) resting flight
