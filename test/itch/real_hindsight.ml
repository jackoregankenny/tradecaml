(* Hindsight on real orders. For the most traded stocks in a file, follow
   random ghosts through the messages one at a time (see Ghost) and compare.
   Also count the trades at their order's shown price, and how many of those
   passed over an order at that price with a lower number. Of the trades away
   from it, how many were a tick worse for the order, or half a tick, leaving
   out those at the instant of an auction. And after each
   halt, check ghosts resting in it against the one price the auction prints,
   which owes nothing to how Stock or Ghost read the messages around it.

     real_hindsight.exe [file.itch [stocks [ghosts per stock]]] *)

let messages data f =
  let m = Itch.create data and off = ref 0 in
  while !off < Bigarray.Array1.dim data do
    (match Itch.decode m ~off:!off with Message -> () | _ -> failwith "bad frame");
    f m;
    off := Itch.next m
  done

type mark = Trading | Halted | Auction | Print of int

let mark m ~before ~after =
  match Itch.kind m with
  | 'Q' when Itch.qty m > 0 && not before -> Print (Itch.price m)
  | 'Q' | 'H' | 'h' -> Auction
  | 'C' when Itch.printable m = 'N' -> Auction
  | _ -> if after then Trading else Halted

(* Wherever in the halt it was placed, a ghost better than the clearing price
   must fill in the auction and a worse one must still be waiting after it. At
   the price itself it depends who was first. *)
let reopenings h marks =
  let auctions = ref 0 and n = Array.length marks in
  Array.iteri (fun i -> function
      | Print price ->
          incr auctions;
          let first = ref i and last = ref i in
          while !first > 0 && marks.(!first - 1) = Auction do decr first done;
          while !last + 1 < n && marks.(!last + 1) = Auction do incr last done;
          let at = ref (!first - 1) in
          let ghost side ticks better =
            let e = Hindsight.fill h ~at:!at ~side ~price:((price / 100) + ticks) in
            if (if better then e < !first || e > !last else e <= !last) then
              failwith (Printf.sprintf "reopening at %d: a ghost %d ticks away after event %d filled at %d" price ticks !at e)
          in
          while !at >= 0 && marks.(!at) = Halted do
            for d = 1 to 30 do
              ghost Buy d true; ghost Buy (-d) false;
              ghost Sell d false; ghost Sell (-d) true
            done;
            decr at
          done
      | _ -> ()) marks;
  !auctions

let check data ghosts (locate, name) =
  let h = Hindsight.create () in
  let stock = Itch.Stock.create ~tick:100 ~hindsight:h () and slow = Ghost.create () in
  let events = ref [] and marks = ref [] and away = ref [] and auctions = Hashtbl.create 8 in
  messages data (fun m ->
      let before = Itch.Stock.trading stock in
      if Itch.locate m = locate && Itch.Stock.apply stock m then begin
        let e = Ghost.step slow m and time = Itch.timestamp m in
        if Itch.kind m = 'Q' then Hashtbl.replace auctions time ();
        (match e.trade with
         | Some { maker = { side; price; _ }; at; _ } when at <> price ->
             away := (time, if side = Buy then at - price else price - at) :: !away
         | _ -> ());
        events := e :: !events;
        marks := mark m ~before ~after:(Itch.Stock.trading stock) :: !marks
      end);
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
  let reopened = reopenings h (Array.of_list (List.rev !marks)) in
  let jumped = count (fun e -> e.jumped) in
  let shown = count (fun e -> match e.trade with Some { maker; at; _ } -> at = maker.price | None -> false) in
  let away = List.filter (fun (time, _) -> not (Hashtbl.mem auctions time)) !away in
  let worse by = List.length (List.filter (fun (_, x) -> x = by) away) in
  Printf.printf "%-8s %8d events %6d trades, %6d at the shown price, %d of them out of turn; %d away outside auctions, %d by a tick, %d by half; %d reopenings; %d ghosts: %d marketable, %d never filled\n%!"
    name n (count (fun e -> Option.is_some e.trade)) shown jumped (List.length away) (worse 100) (worse 50) reopened ghosts !marketable !never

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
