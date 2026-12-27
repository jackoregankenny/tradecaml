open Md
module M = Map.Make (Int)

type order = { side : Depth.side; price : int; qty : int; born : int }
type action = Add of order | Execute of int | Reduce of int | Remove | Replace of int * order

let limit = max_int lsr 2

let level orders side price =
  M.fold (fun _ o n -> if o.side = side && o.price = price then n + o.qty else n) orders 0

let model orders id action =
  let insert orders id o =
    if M.mem id orders || o.price < -limit || o.price > limit || o.qty <= 0
       || o.qty > max_int - level orders o.side o.price then None
    else Some (M.add id o orders)
  in
  match action, M.find_opt id orders with
  | Add o, _ -> insert orders id o
  | _, None -> None
  | Remove, _ -> Some (M.remove id orders)
  | (Execute n | Reduce n), Some o ->
      if n <= 0 || n > o.qty then None
      else if n = o.qty then Some (M.remove id orders)
      else Some (M.add id { o with qty = o.qty - n } orders)
  | Replace (new_id, fresh), Some o -> insert (M.remove id orders) new_id { fresh with side = o.side }

let apply b id = function
  | Add { side; price; qty; born } -> Orders.add b ~id ~side ~price ~qty ~born
  | Execute qty -> Orders.execute b ~id ~qty
  | Reduce qty -> Orders.reduce b ~id ~qty
  | Remove -> Orders.remove b ~id
  | Replace (new_id, { price; qty; born; _ }) -> Orders.replace b ~id ~new_id ~price ~qty ~born

let verify b orders =
  let d = Orders.depth b in
  assert (Orders.count b = M.cardinal orders && Depth.dropped d = 0);
  let bids = ref M.empty and asks = ref M.empty in
  M.iter (fun id o ->
      assert (Orders.mem b id && Orders.side b id = o.side && Orders.price b id = o.price);
      assert (Orders.qty b id = o.qty && Orders.born b id = o.born);
      let levels = match o.side with Bid -> bids | Ask -> asks in
      levels := M.update o.price (fun q -> Some (Option.value ~default:0 q + o.qty)) !levels) orders;
  let check side levels best start stop =
    let n = List.length levels in
    assert (Depth.count d side = n);
    assert (best = (match levels with [] -> stop | (p, _) :: _ -> p));
    let prev = ref start and total = ref 0 in
    List.iteri (fun i (p, q) ->
        assert (Depth.next d side !prev = p && Depth.level d side i = p && Depth.size d side p = q);
        prev := p;
        total := !total + q) levels;
    assert (Depth.next d side !prev = stop && Depth.level d side n = stop);
    assert (Depth.cum d side n = !total)
  in
  check Depth.Bid (List.rev (M.bindings !bids)) (Depth.best_bid d) max_int min_int;
  check Depth.Ask (M.bindings !asks) (Depth.best_ask d) min_int max_int

let invalid f = match f () with exception Invalid_argument _ -> () | _ -> assert false

let () =
  let b = Orders.create () and orders = ref M.empty in
  let step id action =
    let version = Depth.version (Orders.depth b) in
    (match model !orders id action with
    | None -> invalid (fun () -> apply b id action); assert (Depth.version (Orders.depth b) = version)
    | Some expected -> apply b id action; orders := expected);
    assert (Orders.mem b id = M.mem id !orders);
    verify b !orders
  in
  verify b !orders;
  invalid (fun () -> Orders.side b 0);
  invalid (fun () -> Orders.price b 0);
  invalid (fun () -> Orders.qty b 0);
  invalid (fun () -> Orders.born b 0);
  let huge = { side = Bid; price = limit; qty = max_int; born = min_int } in
  step min_int (Add huge);
  step min_int (Add huge);
  step max_int (Add huge);
  step max_int (Add { huge with side = Ask; price = -limit; born = max_int });
  step min_int (Replace (max_int, huge));
  step min_int (Replace (min_int, { huge with born = max_int }));
  step min_int (Replace (42, { huge with price = min_int }));
  step min_int (Execute min_int);
  step min_int (Reduce 0);
  step min_int (Reduce 1);
  step min_int (Execute max_int);
  step min_int (Reduce (max_int - 1));
  step max_int Remove;
  step 1 (Add { huge with qty = 1; price = -limit });
  step 2 (Add { huge with qty = 2 });
  step 1 (Replace (3, huge));
  step 1 Remove;
  step 2 Remove;
  let r = Random.State.make [| 77 |] in
  let rnd = Random.State.int r in
  let id () = (rnd 160 - 80) * 65536 in
  let order () =
    { side = (if rnd 2 = 0 then Bid else Ask); price = (rnd 50 - 25) * 100_000;
      qty = rnd 50; born = rnd 7 - 3 }
  in
  for _ = 1 to 12_000 do
    let i = id () in
    step i (match rnd 8 with
        | 0 | 1 | 2 -> Add (order ())
        | 3 -> Execute (rnd 45)
        | 4 -> Reduce (rnd 45)
        | 5 -> Remove
        | _ -> Replace (id (), order ()))
  done
