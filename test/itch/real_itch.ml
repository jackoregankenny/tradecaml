open Md

type stock = {
  book : Orders.t;
  live : (int, Depth.side * int * int * int) Hashtbl.t;
  mutable name : string;
  mutable trading : bool;
  mutable adds : int;
  mutable executions : int;
  mutable updates : int;
}

let stock () =
  { book = Orders.create (); live = Hashtbl.create 8; name = ""; trading = false; adds = 0; executions = 0; updates = 0 }

let check_spread s =
  let d = Orders.depth s.book in
  if s.trading && Depth.best_bid d > Depth.best_ask d then
    failwith (Printf.sprintf "%s crossed: %d > %d" s.name (Depth.best_bid d) (Depth.best_ask d))

let check_order b id (side, price, qty, born) =
  assert (Orders.mem b id && Orders.side b id = side && Orders.price b id = price);
  assert (Orders.qty b id = qty && Orders.born b id = born)

let reconcile s =
  let d = Orders.depth s.book and levels = Hashtbl.create 16 in
  assert (Orders.count s.book = Hashtbl.length s.live);
  Hashtbl.iter (fun id ((side, price, qty, _) as order) ->
      check_order s.book id order;
      let key = side, price in
      let old = Option.value ~default:0 (Hashtbl.find_opt levels key) in
      Hashtbl.replace levels key (old + qty)) s.live;
  assert (Depth.dropped d = 0 && Depth.count d Bid + Depth.count d Ask = Hashtbl.length levels);
  Hashtbl.iter (fun (side, p) q -> assert (Depth.size d side p = q)) levels

let update s m born =
  let id = Itch.order_id m in
  let insert id side =
    assert (not (Hashtbl.mem s.live id));
    Hashtbl.add s.live id (side, Itch.price m, Itch.qty m, born)
  in
  s.updates <- s.updates + 1;
  (match Itch.kind m with
  | 'A' | 'F' ->
      insert id (if Itch.side m = 'B' then Bid else Ask);
      s.adds <- s.adds + 1
  | k ->
      let ((side, price, qty, entry) as order) = Hashtbl.find s.live id in
      check_order s.book id order;
      match k with
      | 'D' -> Hashtbl.remove s.live id
      | 'U' -> Hashtbl.remove s.live id; insert (Itch.new_id m) side
      | 'E' | 'C' | 'X' ->
          if k <> 'X' then s.executions <- s.executions + 1;
          let rest = qty - Itch.qty m in
          assert (rest >= 0);
          if rest = 0 then Hashtbl.remove s.live id else Hashtbl.replace s.live id (side, price, rest, entry)
      | _ -> assert false);
  Replay.apply s.book m born

let time ns =
  let s = ns / 1_000_000_000 in
  Printf.sprintf "%02d:%02d:%02d.%09d" (s / 3600) (s / 60 mod 60) (s mod 60) (ns mod 1_000_000_000)

let run path =
  let data = Replay.map path and stocks = Hashtbl.create 10000 and counts = Array.make 256 0 in
  let m = Itch.create data and off = ref 0 and n = ref 0 and first = ref 0 and hours = ref false in
  let stock_for locate =
    match Hashtbl.find_opt stocks locate with
    | Some s -> s
    | None -> let s = stock () in Hashtbl.add stocks locate s; s
  in
  while !off < Bigarray.Array1.dim data do
    if Itch.decode m ~off:!off <> Message then failwith (Printf.sprintf "decode at byte %d" !off);
    if !n = 0 then first := Itch.timestamp m;
    incr n;
    let k = Itch.kind m and locate = Itch.locate m in
    counts.(Char.code k) <- counts.(Char.code k) + 1;
    (try
       match k with
       | 'S' ->
           Printf.printf "system %c %s\n%!" (Itch.event m) (time (Itch.timestamp m));
           (match Itch.event m with
           | 'S' | 'Q' -> hours := true; Hashtbl.iter (fun _ -> check_spread) stocks
           | 'E' -> hours := false
           | _ -> ())
       | 'R' -> (stock_for locate).name <- String.trim (String.init 8 (Itch.stock m))
       | 'H' ->
           let s = stock_for locate in
           s.trading <- Itch.trading_state m = 'T';
           if !hours then check_spread s
       | 'A' | 'F' | 'E' | 'C' | 'X' | 'D' | 'U' ->
           let s = stock_for locate in
           update s m !n;
           if !hours then check_spread s
       | _ -> ()
     with exn ->
       Printf.eprintf "byte %d %c locate %d at %s\n%!" !off k locate (time (Itch.timestamp m));
       raise exn);
    off := Itch.next m
  done;
  assert (!off = Bigarray.Array1.dim data);
  Hashtbl.iter (fun _ -> reconcile) stocks;
  Printf.printf "%d messages, %d stocks, %s–%s ET\n" !n (Hashtbl.length stocks) (time !first) (time (Itch.timestamp m));
  Array.iteri (fun i n -> if n <> 0 then Printf.printf "%c=%d " (Char.chr i) n) counts;
  let top by score =
    Printf.printf "\nBy %s: stock locate updates adds executions\n" by;
    Hashtbl.to_seq stocks |> List.of_seq
    |> List.sort (fun (_, a) (_, b) -> Int.compare (score b) (score a))
    |> List.iteri (fun i (loc, s) ->
        if i < 10 then Printf.printf "%s %d %d %d %d\n" s.name loc s.updates s.adds s.executions)
  in
  top "updates" (fun s -> s.updates);
  top "executions" (fun s -> s.executions)

let () = Replay.with_file run
