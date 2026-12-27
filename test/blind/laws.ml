open Market

(* Just the public tape, with no strategy orders or waiting counts. *)
let record events =
  let book = create_book () in
  Array.mapi (fun event (_, action) ->
      let makers = ref [] and offers = ref [] in
      let traded m n = makers := (m.side, m.price, m.born, n) :: !makers in
      let rest s p n = offers := (s, p, n) :: !offers in
      step ~traded ~rest book event action;
      let sizes = List.map (fun m -> m.side, m.price, m.qty) book.orders in
      !makers, !offers, sizes) events

let total f = List.fold_left (fun sum x -> sum + f x) 0

(* Every non-auction fill gives a stronger bound than a running sum.
   Take the last fill at or better than a threshold in this event. All
   preceding fills on that side must fit too, even ones at better prices.
   The threshold need not itself have an order. At the same tick only
   makers younger than the earliest possible arrival of the last lot
   can contribute. At least one of n must have arrived since the most
   recent request for fewer than n. *)
let check tape events ~delay ~first wants trades =
  let position = ref 0 and gone = Hashtbl.create 8 in
  let wants = Array.of_list wants in
  let delivered i e =
    let time = fst events.(i + first) in
    Int64.add (Int64.of_int time) (Int64.of_int delay) < Int64.of_int (fst events.(e))
  in
  let earliest e side p n =
    let rec find i =
      if i < 0 || delivered i e then i else find (i - 1)
    in
    let size i =
      let bids, asks, _ = wants.(i) in
      total (fun (q, lots) -> if q = p then max 0 lots else 0) (if side = Hindsight.Buy then bids else asks)
    in
    let last = find (e - first - 1) in
    assert (last >= 0 && size last >= n);
    let rec start i = if i > 0 && size (i - 1) >= n then start (i - 1) else i in
    let i = start last in
    let rec arrival j = if delivered i (j + 1) then j else arrival (j + 1) in
    arrival (i + first)
  in
  (* A limit that comes down can't stop what is still on its way. With no
     delay, only steps at the same time can have sent any. *)
  let cap i = match wants.(i) with _, _, Some l -> l | _ -> max_int in
  let steady = Array.for_all (fun (_, _, l) -> let _, _, l' = wants.(0) in l = l') wants in
  let limit e ~taken =
    if steady then cap 0
    else
      let rec last i = if i < 0 || delivered i e then i else last (i - 1) in
      let i = if taken then e - first else last (e - first - 1) in
      if delay > 0 || (i > 0 && not (delivered (i - 1) (i + first))) then max_int else cap i
  in
  let had s p = Option.value ~default:0 (Hashtbl.find_opt gone (s, p)) in
  (* Even when all the fills could have come from makers, the rules
     consume resting lots first. This gives a lower bound on what was
     gone before a take or a reopening. Displaced orders can only add to it. *)
  let pending = ref None in
  let consume () =
    match !pending with
    | None -> ()
    | Some (side, offers, filled) ->
        let left = ref !filled in
        let priority (p, _) (q, _) = if side = Hindsight.Buy then compare q p else compare p q in
        List.iter (fun (p, m) ->
            let k = min !left m in
            Hashtbl.replace gone (side, p) (had side p + k);
            left := !left - k) (List.sort priority offers);
        pending := None
  in
  let previous = ref (first - 1) and bought = ref 0 and sold = ref 0 in
  List.iter (fun (e, side, p, n, taken) ->
      assert (e >= !previous && n > 0);
      (match !pending with
       | Some (s, _, _) when taken || e > !previous || s = side -> consume ()
       | _ -> ());
      if e > !previous then begin
        bought := 0;
        sold := 0;
        for i = !previous + 1 to e do
          let _, _, sizes = tape.(i) in
          Hashtbl.filter_map_inplace (fun (s, p) k ->
              let shown = total (fun (t, q, m) -> if s = t && p = q then m else 0) sizes in
              if shown = 0 then None else Some (min k shown)) gone
        done;
        previous := e
      end;
      position := !position + (if side = Hindsight.Buy then n else -n);
      assert ((if side = Hindsight.Buy then !position else - !position) <= limit e ~taken);
      let opposite = other side in
      if taken then Hashtbl.replace gone (opposite, p) (had opposite p + n)
      else begin
        let arrival = earliest e side p n in
        let prefix = if side = Buy then bought else sold in
        prefix := !prefix + n;
        match snd events.(e) with
        | Auction _ -> ()
        | action ->
            let makers, offers, sizes = tape.(e) in
            let executed = total (fun (s, q, born, m) ->
                let through = match action with Allot _ -> false | _ -> better side p q in
                if s = side && (through || (p = q && born > arrival)) then m else 0) makers in
            let offered = List.filter_map (fun (s, q, m) ->
                if s = opposite && not (better side q p) then
                  let shown = total (fun (t, r, k) -> if t = s && r = q then k else 0) sizes in
                  Some (q, min m (shown - had s q))
                else None) offers in
            assert (!prefix <= executed + total snd offered);
            if !pending = None then pending := Some (opposite, offered, prefix)
      end) trades
