open Working
open Trace
module X = Exchange

let sides = [Buy; Sell]
let signed s n = if s = Buy then n else -n
let could w = function Buy -> could_buy w | Sell -> could_sell w
let live_ids w =
  let ids = ref [] in
  iter w (fun id -> ids := id :: !ids);
  !ids

let settled w (x : X.t) =
  equal "bought" x.bought (bought w);
  equal "sold" x.sold (sold w);
  equal "cash" x.cash (cash w);
  equal "position" (X.position x) (position w);
  equal "live orders" (List.length x.book) (count w);
  List.iter (fun (o : X.order) ->
      if not (live w o.id) || Working.side o.id <> o.side then failwith "missing order";
      equal "price" o.price (price w o.id);
      equal "left" o.left (left w o.id);
      equal "traded" o.traded (traded w o.id);
      equal "unanswered" 0 (unanswered w o.id);
      let at_price = List.fold_left (fun n (a : X.order) ->
          if o.side = a.side && o.price = a.price then n + a.left else n) 0 x.book in
      equal "wanted_at" at_price (wanted_at w o.side ~price:o.price)) x.book;
  List.iter (fun s ->
      let total = List.fold_left (fun n (o : X.order) ->
          if o.side = s then n + o.left else n) 0 x.book in
      equal "could" total (could w s);
      equal "wanted" total (wanted w s)) sides

let trial ~ladder seed =
  run (if ladder then "ladders" else "individual orders") seed (fun draw log ->
      let note fmt = Printf.ksprintf log fmt in
      let w = create () and x = X.create ~named:(seed mod 4 < 2) ~reopens:(seed mod 3 = 0) in
      let flight = Queue.create () and replies = Queue.create () in
      let now = ref 0 and limit = ref (3 + draw 14) in
      let bounds = [Buy, ref !limit; Sell, ref !limit] in
      let risk s = signed s (X.position x) + X.exposure x flight s in
      let quiet () = Queue.is_empty flight && Queue.is_empty replies && unsent w = 0 in
      let check ?(recovering = false) () =
        List.iter (fun (s, bound) ->
            let actual = risk s in
            if actual > !bound then
              Printf.ksprintf failwith "%s position %d plus possible fills exceeds %d (got %d)"
                (side s) (X.position x) !bound actual;
            let reported = if s = Buy then bought w else sold w in
            let true_fills = if s = Buy then x.bought else x.sold in
            let possible = X.exposure x flight s in
            if possible > could w s || true_fills + possible > reported + could w s then
              Printf.ksprintf failwith "%s could %d, venue %d, unreported fills %d"
                (side s) (could w s) possible (true_fills - reported)) bounds;
        if not recovering && quiet () then settled w x
      in
      (* On a cut, grandfather only the risk present at that instant. *)
      let set_limit n =
        note "limit %d" n;
        limit := n;
        List.iter (fun (s, bound) -> bound := max n (risk s)) bounds
      in
      let enqueue q m = Queue.add (!now + draw 7, m) q in
      (* What was last asked of each order. After a refusal, only the answers to
         the rest say where it will be. *)
      let last = Hashtbl.create 32 and refused = Hashtbl.create 32 in
      let send protected =
        check ();
        while unsent w > 0 do
          let #{ id; action; side; price; total } = take w in
          let m = id, action, side, price, total in
          log (message m);
          if List.mem id protected then failwith "gave up queue priority";
          Hashtbl.replace last id (price, total);
          enqueue flight m;
          check ()
        done
      in
      let ladder_order levels =
        let protected = List.filter (fun id ->
            let s = Working.side id in
            if unanswered w id = 0 then Hashtbl.remove refused id;
            let p, q =
              if unanswered w id = 0 then price w id, left w id
              else let p, n = Hashtbl.find last id in p, n - traded w id
            in
            let requested = List.fold_left (fun a (d, r, n) ->
                if d = s && p = r then a + n else a) 0 levels in
            (* A lower limit can force a cut despite an unchanged request. *)
            not (Hashtbl.mem refused id) && q > 0 && requested >= wanted_at w s ~price:p &&
            signed s (position w) + could w s <= !limit) (live_ids w) in
        List.iter (fun (s, price, lots) ->
            note "want %s %d %d" (side s) price lots;
            want w s ~price ~lots;
            check ()) levels;
        note "update %d" !limit;
        update w ~limit:!limit;
        send protected
      in
      let spare s = max 0 (!limit - signed s (position w) - could w s) in
      let place_one s price lots =
        let lots = min lots (spare s) in
        if lots > 0 then begin
          note "place %s %d %d" (side s) price lots;
          ignore (place w s ~price ~lots);
          send []
        end
      in
      let change_one id price lots =
        let s = Working.side id in
        let lots =
          if signed s (position w) + could w s > !limit then 0
          else min lots (left w id + spare s)
        in
        note "change %d %d %d" id price lots;
        let unchanged = unanswered w id = 0 && Working.price w id = price && left w id = lots in
        change w id ~price ~lots;
        send (if unchanged then [id] else [])
      in
      let random_side () = if draw 2 = 0 then Buy else Sell in
      let tick s = 10 - signed s (1 + draw 3) in
      let pick xs = List.nth xs (draw (List.length xs)) in
      let levels = ref [] in
      let strategy () =
        if seed mod 2 = 0 && draw 6 = 0 then set_limit (draw 17);
        if ladder then begin
          if draw 3 = 0 then
            levels := List.init (1 + draw 8) (fun _ ->
                let s = random_side () in s, tick s, 1 + draw 7);
          ladder_order !levels
        end
        else
          let ids = live_ids w in
          if ids = [] || draw 3 = 0 then
            let s = random_side () in place_one s (tick s) (1 + draw 7)
          else
            let id = pick ids in
            let price = if draw 2 = 0 then price w id else tick (Working.side id) in
            change_one id price (draw 8)
      in
      (* Where nothing is said about later changes, say so. *)
      let over id = if not x.reopens && live w id && left w id = 0 then closed w id in
      let deliver = function
        | X.Accepted (id, price, left) ->
            note "accepted %d %d %d" id price left; accepted w id ~price ~left; over id
        | X.Rejected id ->
            note "rejected %d" id;
            Hashtbl.replace refused id ();
            rejected w id
        | X.Filled (id, price, lots) ->
            note "filled %d %d %d" id price lots; filled w id ~price ~lots; over id
        | X.Dropped (id, lots) -> note "dropped %d %d" id lots; dropped w id ~lots; over id
      in
      let due q f =
        while not (Queue.is_empty q) && fst (Queue.peek q) <= !now do
          f (snd (Queue.take q));
          check ()
        done
      in
      let network noisy =
        due flight (fun m ->
            let refuse = noisy && draw 5 = 0 in
            let immediate = if noisy && draw 4 = 0 then Some (draw 3 <> 0) else None in
            let reply = X.receive x m ~refuse ~immediate in
            let outcome = match reply with
              | None -> " gone"
              | Some (X.Rejected _) -> " refused"
              | Some (X.Filled _) -> " filled 1"
              | Some (X.Dropped _) -> " dropped 1"
              | Some (X.Accepted _) -> ""
            in
            note "arrived %s%s" (message m) outcome;
            Option.iter (enqueue replies) reply);
        due replies deliver
      in
      (* The unreported fills go last. An increase they followed may have been
         lost, and without it they could look like the end of the order. *)
      let disconnect () =
        log "disconnect";
        let missed = Queue.fold (fun fills -> function
            | _, (X.Filled _ as a) -> a :: fills
            | _ -> fills) [] replies |> List.rev in
        Queue.clear flight;
        Queue.clear replies;
        List.iter (fun id ->
            let price, left = match X.find x id with
              | None -> price w id, 0
              | Some o -> o.price, o.left
            in
            let left = List.fold_left (fun n -> function
                | X.Filled (i, _, lots) when i = id -> n + lots
                | _ -> n) left missed in
            note "found %d %d %d" id price left;
            found w id ~price ~left;
            check ~recovering:true ()) (live_ids w);
        List.iter (fun a -> deliver a; check ~recovering:true ()) missed;
        check ()
      in
      set_limit !limit;
      for i = 1 to 120 do
        now := i;
        if draw 3 <> 0 then strategy ();
        network true;
        if x.book <> [] && draw 2 = 0 then begin
          let o = pick x.book in
          let lots = 1 + draw o.left and trade = draw 4 <> 0 in
          note "venue %s %d %d" (if trade then "fill" else "drop") o.id lots;
          enqueue replies (X.remove x o lots ~trade);
          check ()
        end;
        if draw 40 = 0 then disconnect ()
      done;
      let flush () =
        now := !now + 7; network false;
        now := !now + 7; network false;
        if not (quiet ()) then failwith "network did not drain";
        check ()
      in
      flush ();
      let target = [Buy, 9, 4; Buy, 8, 3; Sell, 11, 5; Sell, 12, 4] in
      let ask () =
        if ladder then ladder_order target
        else begin
          (* Keep one order per target price. Reuse its capacity, then
             return for any lots that were tied up by cancellations. *)
          let remaining = ref target in
          List.iter (fun id ->
              let s = Working.side id and p = price w id in
              match List.find_opt (fun (d, r, _) -> d = s && r = p) !remaining with
              | None -> change_one id p 0
              | Some ((_, _, n) as level) ->
                  remaining := List.filter ((<>) level) !remaining;
                  change_one id p n) (live_ids w);
          List.iter (fun (s, p, n) -> place_one s p n) !remaining
        end
      in
      (* With a fixed position, a cut can free capacity for the next round.
         Existing orders may already occupy some of the worse prices. *)
      for _ = 1 to 4 do ask (); flush () done;
      ask ();
      if not (quiet ()) then failwith "messages did not stop";
      List.iter (fun s ->
          let asked = List.fold_left (fun a (d, price, n) ->
              if d <> s then a else begin
                if wanted_at w s ~price > n then failwith "too much at a price";
                a + n
              end) 0 target in
          let room = max 0 (!limit - signed s (position w)) in
          equal "settled quantity" (min room asked) (wanted w s);
          List.iter (fun (o : X.order) ->
              if o.side = s && not (List.exists (fun (d, p, _) ->
                  d = s && p = o.price) target) then failwith "unwanted price") x.book) sides)
