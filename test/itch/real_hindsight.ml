(* Hindsight on real orders. For the most traded stocks in a file, place random
   ghosts and follow each through the messages with no births and no index: it
   remembers the ids queued ahead of it and waits for anyone else to trade.

   Also measure the assumption both rest on, price-time priority: an execution
   breaks it if an older displayed order waits at that price, or any at a better.

     real_hindsight.exe [file.itch [stocks [ghosts per stock]]] *)
open Md

type order = { side : Hindsight.side; price : int; qty : int }

type event =
  | Rest of int * order  (* id *)
  | Trade of int * order * int  (* the order before it traded, and how much *)
  | Shrink of int * int
  | Remove of int
  | Replace of int * int * order
  | Cross of int

let better side a b = match side with Hindsight.Buy -> a > b | Sell -> a < b

module Ids = Map.Make (Int)

let find live id = Ids.find id live

let shrink live id qty =
  let o = find live id in
  assert (o.qty >= qty);
  if o.qty = qty then Ids.remove id live else Ids.add id { o with qty = o.qty - qty } live

let step live = function
  | Rest (id, o) -> Ids.add id o live
  | Trade (id, _, qty) | Shrink (id, qty) -> shrink live id qty
  | Remove id -> Ids.remove id live
  | Replace (id, new_id, o) -> Ids.add new_id o (Ids.remove id live)
  | Cross _ -> live

let event live m =
  let price = Itch.price and qty = Itch.qty and id = Itch.order_id in
  match Itch.kind m with
  | 'A' | 'F' -> Some (Rest (id m, { side = (if Itch.side m = 'B' then Buy else Sell); price = price m; qty = qty m }))
  | 'E' | 'C' -> Some (Trade (id m, find live (id m), qty m))
  | 'X' -> Some (Shrink (id m, qty m))
  | 'D' -> Some (Remove (id m))
  | 'U' -> Some (Replace (id m, Itch.new_id m, { (find live (id m)) with price = price m; qty = qty m }))
  | 'Q' -> Some (Cross (if qty m > 0 then price m else 0))
  | _ -> None

(* Would the ghost have traded in this event? *)
let meets side price ahead = function
  | Trade (id, o, _) -> o.side = side && (better side price o.price || (o.price = price && not (Ids.mem id ahead)))
  | Rest (_, o) | Replace (_, _, o) -> o.side <> side && not (better side o.price price)
  | Cross p -> p > 0 && better side price p
  | Shrink _ | Remove _ -> false

let truth events live ~at ~side ~price =
  if Ids.exists (fun _ o -> o.side <> side && not (better side o.price price)) live then Hindsight.marketable
  else begin
    let ahead = Ids.filter (fun _ o -> o.side = side && o.price = price) live in
    let e = ref (at + 1) in
    while !e < Array.length events && not (meets side price ahead events.(!e)) do incr e done;
    if !e = Array.length events then Hindsight.never else !e
  end

(* Every message for one locate. *)
let scan data locate f =
  let m = Itch.create data and off = ref 0 in
  while !off < Bigarray.Array1.dim data do
    (match Itch.decode m ~off:!off with Message -> () | _ -> failwith "bad frame");
    if Itch.locate m = locate then f m;
    off := Itch.next m
  done

let check data ghosts (locate, name) =
  let h = Hindsight.create () and book = Orders.create () in
  let live = ref Ids.empty and events = ref [] and trades = ref 0 and jumped = ref 0 in
  scan data locate (fun m ->
      match event !live m with
      | None -> ()
      | Some e ->
          (match e with
           | Trade (id, o, _) ->
               incr trades;
               let first = Orders.born book id in
               let ahead i a =
                 a.side = o.side && (better o.side a.price o.price || (a.price = o.price && Orders.born book i < first))
               in
               if Ids.exists ahead !live then incr jumped
           | _ -> ());
          Replay.record h book m;
          live := step !live e;
          events := e :: !events);
  let events = Array.of_list (List.rev !events) in
  let n = Array.length events and rng = Random.State.make [| locate |] in
  let ats = Array.init ghosts (fun _ -> Random.State.int rng n) in
  Array.sort Int.compare ats;
  let live = ref Ids.empty and next = ref 0 and marketable = ref 0 and never = ref 0 in
  Array.iter (fun at ->
      while !next <= at do live := step !live events.(!next); incr next done;
      let side = if Random.State.bool rng then Hindsight.Buy else Sell in
      (* Where orders really rest: beside a random live one, or a tick off it. *)
      let near = List.filter (fun (_, o) -> o.side = side) (Ids.bindings !live) in
      if near <> [] then begin
        let best = List.fold_left (fun p (_, o) -> if better side o.price p then o.price else p) (snd (List.hd near)).price near in
        let inside = List.filter (fun (_, o) -> abs (o.price - best) <= 2000) near in
        let _, o = List.nth inside (Random.State.int rng (List.length inside)) in
        let price = Int.max 1 (o.price + (100 * (Random.State.int rng 5 - 2))) in
        let want = truth events !live ~at ~side ~price and got = Hindsight.fill h ~at ~side ~price in
        if want = Hindsight.marketable then incr marketable else if want = Hindsight.never then incr never;
        if want <> got then failwith (Printf.sprintf "%s: ghost at event %d, price %d: followed %d, Hindsight %d" name at price want got)
      end) ats;
  Printf.printf "%-8s %8d events %6d trades %4d out of priority  %6d ghosts: %d marketable, %d never\n%!"
    name n !trades !jumped ghosts !marketable !never

let run ?(stocks = 12) ?(ghosts = 2000) path =
  let data = Replay.map path in
  let names = Hashtbl.create 10_000 and trades = Array.make 65536 0 in
  let m = Itch.create data and off = ref 0 in
  while !off < Bigarray.Array1.dim data do
    (match Itch.decode m ~off:!off with Message -> () | _ -> failwith "bad frame");
    (match Itch.kind m with
     | 'R' -> Hashtbl.replace names (Itch.locate m) (String.trim (String.init 8 (Itch.stock m)))
     | 'E' | 'C' -> trades.(Itch.locate m) <- trades.(Itch.locate m) + 1
     | _ -> ());
    off := Itch.next m
  done;
  List.init 65536 Fun.id
  |> List.sort (fun a b -> Int.compare trades.(b) trades.(a))
  |> List.filteri (fun i l -> i < stocks && trades.(l) > 0)
  |> List.iter (fun l -> check data ghosts (l, Hashtbl.find names l))

let () =
  match Array.to_list Sys.argv with
  | [ _; path; stocks; ghosts ] -> run path ~stocks:(int_of_string stocks) ~ghosts:(int_of_string ghosts)
  | [ _; path ] -> run path
  | _ -> Replay.with_file run
