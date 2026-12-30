(* A persistent map of real prices to queues. Try FOK on a copy and discard
   on a short fill. No page arithmetic or explicit arrival sequence in the model. *)
open Checked
module Prices = Map.Make (Int)

type book = {
  bids : (int * int) list Prices.t;
  asks : (int * int) list Prices.t;
  fills : (int * int * int * int) list;
}

let empty = { bids = Prices.empty; asks = Prices.empty; fills = [] }
let ladder b = function Buy -> b.bids | Sell -> b.asks
let opposite = function Buy -> Sell | Sell -> Buy
let best = function Buy -> Prices.max_binding_opt | Sell -> Prices.min_binding_opt

let set b side p queue =
  let m = ladder b side in
  let m = if queue = [] then Prices.remove p m else Prices.add p queue m in
  match side with Buy -> { b with bids = m } | Sell -> { b with asks = m }

let locate b id =
  let exception Found of side * int * (int * int) list * int in
  try
    List.iter (fun side ->
      Prices.iter (fun p queue ->
        match List.assoc_opt id queue with
        | None -> ()
        | Some q -> raise (Found (side, p, queue, q))) (ladder b side)) [Buy; Sell];
    None
  with Found (s, p, queue, q) -> Some (s, p, queue, q)

let depth_of queue = List.fold_left (fun sum (_, q) -> sum + q) 0 queue

let submit b id side p q tif =
  if q <= 0 || Option.is_some (locate b id) then invalid_arg "order";
  if tif = Day && (p = min_int || p = max_int) then invalid_arg "price";
  let contra = opposite side in
  let rec sweep state left =
    match best contra (ladder state contra) with
    | Some (price, (maker, lots) :: tail) when left > 0 && (if side = Buy then p >= price else p <= price) ->
        let fill = min left lots in
        let queue = if lots = fill then tail else (maker, lots - fill) :: tail in
        let state = set state contra price queue in
        sweep { state with fills = (id, maker, price, fill) :: state.fills } (left - fill)
    | _ when left = 0 -> (q, state)
    | _ ->
        match tif with
        | Fok -> (0, b)
        | Ioc -> (q - left, state)
        | Day ->
            let queue = Option.value ~default:[] (Prices.find_opt p (ladder state side)) in
            if left > max_int - depth_of queue then invalid_arg "depth";
            (q - left, set state side p (queue @ [id, left]))
  in
  sweep b q

let replace b id p q =
  match locate b id with
  | None -> (0, b)
  | Some (side, old, queue, lots) ->
      if q > 0 && p = old && q <= lots then
        (0, set b side p (List.map (fun (i, l) -> (i, if i = id then q else l)) queue))
      else
        let removed = set b side old (List.remove_assoc id queue) in
        if q <= 0 then (0, removed) else submit removed id side p q Day

let invalid f = match f () with exception Invalid_argument _ -> true | _ -> false

let verify (b : t) model =
  let n = Array.length b.orders / stride in
  let length n a = assert (Array.length a = n) in
  length (stride * n) b.orders;
  length (4 * n) b.slots;
  assert (b.mask = (2 * n) - 1);
  (* An order's fields, and its number, from its offset. *)
  let field k s = b.orders.(s + k) in
  let id_of = field 0 and qty_of = field 1 and level_of = field 2 and prev_of = field 3 and next_of = field 4 in
  let number s = assert (s >= 0 && s mod stride = 0 && s / stride < n); s / stride in
  assert (n >= 16 && n land (n - 1) = 0 && b.used <= n);
  let live = Array.make n false and indexed = Array.make n false in
  for k = 0 to b.mask do
    let s = b.slots.((2 * k) + 1) in
    if s <> nil then begin
      assert (not indexed.(number s));
      indexed.(number s) <- true;
      assert (b.slots.(2 * k) = id_of s);
      let h = ref (hash b.mask (id_of s)) in
      while !h <> k do assert (b.slots.((2 * !h) + 1) <> nil); h := (!h + 1) land b.mask done
    end
  done;
  let seen = ref 0 in
  let check side (l : Checked.ladder) =
    let map = ladder model side and cap = Array.length l.index in
    let physical p = if side = Buy then p else -p in
    let sentinel = if side = Buy then min_int else max_int in
    let top = match best side map with None -> sentinel | Some (p, _) -> p in
    assert (l.best = (if Prices.is_empty map then min_int else physical top));
    assert ((if side = Buy then best_bid b else best_ask b) = top);
    assert (level b side (-1) = sentinel && level b side max_int = sentinel);
    assert (depth b side min_int = 0 && depth b side max_int = 0);
    List.iter (length cap) [l.base; l.count];
    List.iter (length (16 * cap)) [l.head; l.tail; l.qty];
    assert (l.pages >= 0 && l.pages <= cap && cap land (cap - 1) = 0);
    length (cache_mask + 1) l.cache;
    Array.iter (fun j -> assert (j >= 0 && j < cap)) l.cache;
    let sorted = Prices.bindings map in
    let sorted = if side = Buy then List.rev sorted else sorted in
    List.iteri (fun rank (price, _) -> assert (level b side rank = price)) sorted;
    let pages = Array.make cap false and levels = ref 0 in
    Array.iteri (fun k j ->
      assert (not pages.(j));
      pages.(j) <- true;
      let base = l.base.(j) in
      if k < l.pages then begin
        assert (base land 15 = 0 && l.count.(j) > 0);
        if k > 0 then assert (l.base.(l.index.(k - 1)) < base)
      end else assert (base = max_int && l.count.(j) = 0);
      let count = ref 0 in
      for offset = 0 to 15 do
        let i = 16 * j + offset in
        if l.head.(i) = nil then assert (l.tail.(i) = nil && l.qty.(i) = 0)
        else begin
          assert (k < l.pages && base + offset <> min_int);
          let p = physical (base + offset) in
          assert (p > min_int && p < max_int);
          let queue = Prices.find p map in
          let total = depth_of queue in
          assert (total > 0 && l.qty.(i) = total && depth b side p = total);
          incr levels;
          let prev = ref nil and slot = ref l.head.(i) in
          List.iter (fun (id, qty) ->
            let s = !slot in
            assert (indexed.(number s) && not live.(number s) && prev_of s = !prev);
            live.(number s) <- true;
            incr count; incr seen;
            assert (level_of s = (if side = Buy then i else lnot i));
            assert (id_of s = id && qty_of s = qty && qty > 0 && resting b id = qty);
            prev := s; slot := next_of s) queue;
          assert (!slot = nil && !prev = l.tail.(i))
        end
      done;
      assert (l.count.(j) = !count)) l.index;
    assert (!levels = Prices.cardinal map && level b side !levels = sentinel)
  in
  check Buy b.bids; check Sell b.asks;
  assert (best_bid b < best_ask b && !seen = orders b && live = indexed);
  let s = ref b.free in
  while !s <> nil do
    assert (not live.(number !s)); live.(number !s) <- true; incr seen; s := next_of !s
  done;
  assert (!seen = n);
  let capacity = Array.length b.t_qty in
  List.iter (length capacity) [b.t_price; b.t_maker; b.t_taker];
  assert (trades b = List.length model.fills && trades b <= capacity);
  List.iteri (fun i trade ->
    let k = trades b - 1 - i in
    assert ((trade_taker b k, trade_maker b k, trade_price b k, trade_qty b k) = trade)) model.fills;
  List.iter (fun read ->
    assert (invalid (fun () -> read b (-1)) && invalid (fun () -> read b (trades b))))
    [trade_price; trade_qty; trade_taker; trade_maker]

let scenario collisions =
  assert (invalid (fun () -> create ~orders:(-1) ()));
  let b = create ~orders:0 () and model = ref empty in
  let steps = ref 0 and rejected = ref 0 in
  let run engine reference =
    incr steps;
    let expected, state =
      try reference !model with Invalid_argument _ -> incr rejected; (-1, !model)
    in
    let actual = try engine () with Invalid_argument _ -> -1 in
    assert (expected = actual);
    model := state;
    verify b state
  in
  let add id side price qty tif =
    run (fun () -> limit b ~id ~side ~price ~qty ~tif) (fun m -> submit m id side price qty tif)
  and change id price qty =
    run (fun () -> amend b ~id ~price ~qty) (fun m -> replace m id price qty)
  and sweep id side qty =
    run (fun () -> market b ~id ~side ~qty)
      (fun m -> submit m id side (if side = Buy then max_int else min_int) qty Ioc)
  and remove id =
    run (fun () -> Bool.to_int (cancel b ~id))
      (fun m -> (Bool.to_int (Option.is_some (locate m id)), snd (replace m id 0 0)))
  and clear () =
    run (fun () -> clear_trades b; 0) (fun m -> (0, { m with fills = [] }))
  in
  if collisions then begin
    (* Growth during a sweep, long wraparound probes, colliding cache keys. *)
    let colliding i = 1077 + (i lsl 32) in
    assert (hash 4095 (colliding 0) = 4095);
    for i = 0 to 519 do add (colliding i) Sell ((i * 197 mod 521) * 1024) 1 Day done;
    for i = 0 to 9 do remove (colliding (i * 7)) done;
    sweep min_int Buy max_int;
    clear ()
  end else begin
    add min_int Buy 15 3 Day;
    add max_int Buy 15 2 Day;
    change min_int 15 2;
    change min_int 15 3;
    change max_int 14 1;
    change max_int 15 1;
    sweep 0 Sell 4;
    let pick a = a.(Random.int (Array.length a)) in
    let edges = [|min_int; min_int + 1; min_int + 15; min_int + 16; max_int - 16; max_int - 1; max_int|] in
    let price side =
      if Random.int 10 = 0 then pick edges
      else
        let spacing = pick [|16; 16; 1024|] in
        let sign = if side = Buy then -1 else 1 in
        sign * spacing * Random.int 16 + pick [|-1; 0; 1|]
    in
    let lots () = if Random.int 16 = 0 then pick [|min_int; -1; 0; max_int; max_int - 1|] else 1 + Random.int 9 in
    Random.init 1729;
    for step = 1 to 100_000 do
      let id = pick [|min_int; max_int; 0; Random.int 120; Random.int 120; Random.int 120; step + 200|] in
      let side = if Random.bool () then Buy else Sell in
      if trades b > 600 then clear ();
      match Random.int 20 with
      | 0 -> sweep id side (lots ())
      | 1 | 2 | 3 -> remove id
      | 4 | 5 | 6 | 7 | 8 ->
          (match locate !model id with
           | Some (s, p, _, _) -> change id (pick [|p; p; price s; price side|]) (lots ())
           | None -> change id (price side) (lots ()))
      | 9 | 10 | 11 -> add id side (price (opposite side)) (lots ()) (pick [|Fok; Ioc; Day|])
      | _ -> add id side (price side) (lots ()) Day
    done
  end;
  Printf.printf "%d steps, %d rejected, order capacity %d, trade capacity %d\n"
    !steps !rejected (Array.length b.orders / stride) (Array.length b.t_qty)

let stress () =
  scenario true;
  scenario false

(* Simulate exhaustion at the first Grow allocation during a reprice. *)
let fault () =
  let b = create ~orders:16 () in
  let add id price = ignore (limit b ~id ~side:Buy ~price ~qty:1 ~tif:Day) in
  (* Two pages fill the index, so a third needs memory. *)
  add 1 0; add 2 16;
  Grow.fail_next := true;
  (try ignore (amend b ~id:1 ~price:32 ~qty:1); assert false with Out_of_memory -> ());
  Printf.printf "after failed amend, order count = %d, lots for id 1 = %d\n%!" (orders b) (resting b 1);
  assert (orders b = 2 && resting b 1 = 1)

(* Reserve a spare page, fill the order pool and fail on pool growth.
   The next market order should still find a valid maker. *)
let bounds () =
  let b = create ~orders:16 () in
  let add id price = ignore (limit b ~id ~side:Buy ~price ~qty:1 ~tif:Day) in
  add 1 0; add 2 16;
  assert (cancel b ~id:2);
  for id = 2 to 16 do add id 0 done;
  Grow.fail_next := true;
  (try add 17 16; assert false with Out_of_memory -> ());
  Printf.printf "after failed limit: best bid %d, level 0 is %d\n%!" (best_bid b) (level b Buy 0);
  assert (market b ~id:18 ~side:Sell ~qty:1 = 1)

(* Use T = 256 so the documented hard limits are reachable in a small test. *)
let capacity () =
  assert (max_orders = 16 && max_trades = 256);
  assert (invalid (fun () -> create ~orders:17 ()));
  let b = create ~orders:16 () in
  let add id = limit b ~id ~side:Buy ~price:(16 * id) ~qty:1 ~tif:Day in
  for i = 1 to 16 do assert (add i = 0) done;
  assert (invalid (fun () -> limit b ~id:0 ~side:Sell ~price:1 ~qty:1 ~tif:Day));
  assert (orders b = 16 && trades b = 0);
  assert (amend b ~id:1 ~price:512 ~qty:1 = 0 && orders b = 16);
  for i = 1 to 16 do
    assert (market b ~id:0 ~side:Sell ~qty:16 = 16);
    if i < 16 then for j = 1 to 16 do assert (add j = 0) done
  done;
  assert (trades b = 256 && add 1 = 0);
  assert (invalid (fun () -> market b ~id:0 ~side:Sell ~qty:1));
  assert (invalid (fun () -> amend b ~id:1 ~price:1 ~qty:2));
  assert (resting b 1 = 1 && best_bid b = 16 && trades b = 256);
  clear_trades b;
  assert (market b ~id:0 ~side:Sell ~qty:1 = 1 && trades b = 1)

let () =
  match Array.to_list Sys.argv with
  | [_; "fault"] -> fault ()
  | [_; "bounds"] -> bounds ()
  | [_; "capacity"] -> capacity ()
  | _ -> stress ()
