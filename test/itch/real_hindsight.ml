(* Hindsight on real orders. For the most traded stocks in a file, follow
   random ghosts through the messages one at a time (see Ghost) and compare.
   Also count the trades that passed over an earlier order at their price,
   which the price-time priority behind both would rule out.

     real_hindsight.exe [file.itch [stocks [ghosts per stock]]] *)

let messages data f =
  let m = Itch.create data and off = ref 0 in
  while !off < Bigarray.Array1.dim data do
    (match Itch.decode m ~off:!off with Message -> () | _ -> failwith "bad frame");
    f m;
    off := Itch.next m
  done

let check data ghosts (locate, name) =
  let h = Hindsight.create () in
  let stock = Itch.Stock.create ~tick:100 ~hindsight:h () and slow = Ghost.create () and events = ref [] in
  messages data (fun m -> if Itch.locate m = locate && Itch.Stock.apply stock m then events := Ghost.step slow m :: !events);
  let events = Array.of_list (List.rev !events) and rng = Random.State.make [| locate |] in
  let count f = Array.fold_left (fun n e -> if f e then n + 1 else n) 0 events in
  let n = Array.length events and marketable = ref 0 and never = ref 0 in
  assert (n = Itch.Stock.events stock);
  for _ = 1 to ghosts do
    let at = Random.State.int rng n and side = if Random.State.bool rng then Hindsight.Buy else Sell in
    let e = events.(at) in
    let touch = match side with Buy -> e.bid | Sell -> e.ask in
    let price = if touch = min_int || touch = max_int then 100 * 100 else (touch / 100 * 100) + (100 * (Random.State.int rng 21 - 10)) in
    let price = Int.max 0 price in
    let want = Ghost.fate events ~at ~side ~price and got = Hindsight.fill h ~at ~side ~price:(price / 100) in
    if want = Hindsight.marketable then incr marketable else if want = Hindsight.never then incr never;
    if want <> got then
      failwith (Printf.sprintf "%s: ghost after event %d at %d: followed to %d, Hindsight says %d" name at price want got)
  done;
  let jumped = count (fun e -> e.jumped) in
  Printf.printf "%-8s %8d events %6d trades, %d out of turn; %d ghosts: %d marketable, %d never filled\n%!" name n
    (count (fun e -> Option.is_some e.trade)) jumped ghosts !marketable !never

let run ?(stocks = 12) ?(ghosts = 2000) path =
  let data = Replay.map path and names = Array.make 65536 "" and trades = Array.make 65536 0 in
  messages data (fun m ->
      let l = Itch.locate m in
      match Itch.kind m with
      | 'R' -> names.(l) <- String.trim (String.init 8 (Itch.stock m))
      | 'E' | 'C' -> trades.(l) <- trades.(l) + 1
      | _ -> ());
  List.init 65536 Fun.id
  |> List.sort (fun a b -> Int.compare trades.(b) trades.(a))
  |> List.filteri (fun i l -> i < stocks && trades.(l) > 0)
  |> List.iter (fun l -> check data ghosts (l, names.(l)))

let () =
  match Sys.argv with
  | [| _; path; stocks; ghosts |] -> run path ~stocks:(int_of_string stocks) ~ghosts:(int_of_string ghosts)
  | [| _; path |] -> run path
  | _ -> Replay.with_file run
