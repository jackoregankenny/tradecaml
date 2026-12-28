type side = Working.side = Buy | Sell
type action = Working.action = New | Reduce | Move | Cancel
type message = Working.message

type request = { sent : int; action : action; price : int; total : int }
type order = {
  id : int;
  slot : int;
  price : int;
  since : int;
  left : int;
  traded : int;
  pending : request list;
}

type t = {
  mutable orders : order list;
  mutable ids : int list;
  mutable serial : int;
  mutable taken : int;
  mutable wants : (side * int * int) list;
  mutable fills : (side * int * int) list;
}

let create () =
  { orders = []; ids = []; serial = 0; taken = 0; wants = []; fills = [] }

let no_limit = -1
let side id = if id mod 2 = 0 then Buy else Sell
let valid p = p <> min_int && p <> max_int
let next w = w.serial <- w.serial + 1; w.serial

let add a b =
  if b > max_int - a then invalid_arg "lots";
  a + b

let sum f = List.fold_left (fun n x -> add n (f x)) 0
let volume w s = sum (fun (d, _, n) -> if d = s then n else 0) w.fills
let bought w = volume w Buy
let sold w = volume w Sell
let position w = bought w - sold w
let balance n (s, p, q) =
  let ticks = p * q in
  if ticks / q <> p then invalid_arg "ticks";
  let result = if s = Buy then n - ticks else n + ticks in
  if (if s = Buy then ticks > 0 else ticks < 0) <> (result < n) then invalid_arg "cash";
  result

let cash w = List.fold_left balance 0 (List.rev w.fills)

let lookup w id = List.find_opt (fun o -> o.id = id) w.orders
let live w id = Option.is_some (lookup w id)
let get w id = match lookup w id with Some o -> o | None -> invalid_arg "dead"
let slot w id = (get w id).slot
let price w id = (get w id).price
let left w id = (get w id).left
let traded w id = (get w id).traded
let unanswered w id = List.length (get w id).pending
let count w = List.length w.orders
let iter w (f @ local) =
  let rec walk (f @ local) = function
    | [] -> ()
    | o :: rest -> f o.id; walk f rest
  in
  walk f w.orders

let on_side w s = List.filter (fun o -> side o.id = s) w.orders
let possible o =
  List.fold_left (fun n m -> max n (m.total - o.traded)) o.left o.pending
let could_trade w id = possible (get w id)
let could w s = sum possible (on_side w s)
let could_buy w = could w Buy
let could_sell w = could w Sell

(* Only New and Move change the price or give up time priority. *)
let future o =
  List.fold_left (fun (price, _, since) m ->
      let price, since = match m.action with
        | New | Move -> m.price, m.sent
        | Reduce | Cancel -> price, since
      in
      price, max 0 (m.total - o.traded), since)
    (o.price, o.left, o.since) o.pending

let size o = let _, n, _ = future o in n
let wanted w s = sum size (on_side w s)
let wanted_at w s ~price =
  sum (fun o -> let p, n, _ = future o in if p = price then n else 0) (on_side w s)

let best w s =
  let better, empty = if s = Buy then max, min_int else min, max_int in
  List.fold_left (fun p o ->
      let q, n, _ = future o in if n > 0 then better p q else p) empty (on_side w s)

(* Check quantity totals before publishing a change. *)
let put w o =
  ignore (add o.traded o.left);
  let orders = List.map (fun x -> if x.id = o.id then o else x) w.orders in
  ignore (sum possible (List.filter (fun x -> side x.id = side o.id) orders));
  w.orders <- orders
let known w id = if not (List.mem id w.ids) then invalid_arg "id"

let place w s ~price ~lots =
  if lots <= 0 || not (valid price) then invalid_arg "place";
  ignore (add (could w s) lots);
  let id = 2 * List.length w.ids + (if s = Buy then 0 else 1) in
  let rec free i =
    if List.exists (fun o -> o.slot = i) w.orders then free (i + 1) else i
  in
  let since = next w in
  let pending = [{ sent = since; action = New; price; total = lots }] in
  let o = { id; slot = free 0; price; since; traded = 0; left = 0; pending } in
  w.ids <- id :: w.ids;
  w.orders <- w.orders @ [o];
  id

let change w id ~price ~lots =
  known w id;
  if lots < 0 || not (valid price) then invalid_arg "change";
  Option.iter (fun o ->
      let p, n, _ = future o in
      if lots <> n || (lots > 0 && price <> p) then begin
        let total = add o.traded lots in
        (* A cancel refers to the order where it was going to rest. *)
        let action, price =
          if lots = 0 then Cancel, p
          else if price = p && lots < n then Reduce, p else Move, price
        in
        let m = { sent = next w; action; price; total } in
        put w { o with pending = o.pending @ [m] }
      end) (lookup w id)

let waiting w =
  List.concat_map (fun o ->
      List.filter_map (fun m -> if m.sent > w.taken then Some (m, o.id) else None)
        o.pending) w.orders

let unsent w = List.length (waiting w)
let take w : message =
  let m, id =
    match List.sort (fun (a, _) (b, _) -> compare a.sent b.sent) (waiting w) with
    | [] -> invalid_arg "take"
    | first :: _ -> first
  in
  w.taken <- m.sent;
  #{ id; action = m.action; side = side id; price = m.price; total = m.total }

let closed w id =
  known w id;
  w.orders <- List.filter (fun o -> o.id <> id) w.orders

(* Compare with the confirmed price. Unanswered moves are being discarded. *)
let found w id ~price ~left =
  known w id;
  if not (valid price) || left < 0 then invalid_arg "found";
  if left = 0 then closed w id
  else Option.iter (fun o ->
      let since = if price = o.price then o.since else next w in
      put w { o with price; since; left; pending = [] }) (lookup w id)

(* Check the report's arguments even for a finished id. Then only a fill
   matters. A positive found establishes the order even before take. *)
let report w id f =
  known w id;
  Option.iter (fun o ->
      match o.pending with
      | { action = New; sent; _ } :: _ when sent > w.taken -> invalid_arg "not sent"
      | _ -> f o) (lookup w id)

let answer w id f =
  report w id (fun o ->
      match o.pending with
      | m :: pending when m.sent <= w.taken -> f { o with pending } m
      | _ -> invalid_arg "no question")

(* With nothing left it has finished, unless a message already sent
   could give it more. *)
let settle w o =
  let revivable = List.exists (fun m -> m.sent <= w.taken && m.total > o.traded) o.pending in
  if o.left = 0 && not revivable then closed w o.id else put w o

(* Whatever adds lots goes to the back of the queue. *)
let accepted w id ~price ~left =
  if left < 0 || not (valid price) then invalid_arg "accepted";
  answer w id (fun o m ->
      if left = 0 && m.action = Cancel then closed w id
      else
        let since = match m.action with
          | Reduce | Cancel when price = o.price && left <= o.left -> o.since
          | _ -> m.sent
        in
        settle w { o with price; since; left })

let rejected w id =
  answer w id (fun o m -> if m.action = New then closed w id else settle w o)

let remove w id lots trade =
  if lots <= 0 then invalid_arg "lots";
  report w id (fun o ->
      let o = match o.pending with
        | { action = New; total; _ } :: pending -> { o with left = total; pending }
        | _ -> o
      in
      (* Even a larger fill is authoritative. Never clip the trade. *)
      settle w { o with left = max 0 (o.left - lots);
                        traded = if trade then add o.traded lots else o.traded })

let adjust w s ~price ~lots =
  if lots <= 0 then invalid_arg "lots";
  ignore (add (volume w s) lots);
  w.fills <- (s, price, lots) :: w.fills

let filled w id ~price ~lots =
  if lots > 0 then ignore (add (volume w (side id)) lots);
  remove w id lots true;
  adjust w (side id) ~price ~lots

let dropped w id ~lots = remove w id lots false

let want w s ~price ~lots =
  if valid price && lots > 0 then begin
    ignore (add (sum (fun (d, _, n) -> if d = s then n else 0) w.wants) lots);
    w.wants <- (s, price, lots) :: w.wants
  end

let discard w = w.wants <- []

let priority s a b = if s = Buy then compare b a else compare a b

let levels wants s =
  let prices = List.filter_map (fun (d, p, _) -> if d = s then Some p else None) wants in
  List.sort_uniq (priority s) prices |> List.map (fun p ->
      p, sum (fun (d, q, n) -> if d = s && p = q then n else 0) wants)

let manage w limit s prices =
  let held = if s = Buy then position w else - position w in
  let capacity =
    if limit = no_limit || (held < 0 && limit > max_int + held) then max_int
    else max 0 (limit - held)
  in
  (* Only displace a still wanted order when existing exposure exceeds
     the limit. Otherwise the best prices have first call on spare lots. *)
  let prices =
    if could w s <= capacity then prices
    else
      let room = ref capacity in
      List.filter_map (fun (p, n) ->
          let q = min n !room in
          room := !room - q;
          if q = 0 then None else Some (p, q)) prices
  in
  let orders =
    List.filter_map (fun o ->
        let p, n, time = future o in
        if n = 0 then None else Some (p, time, o.id, n)) (on_side w s)
    |> List.sort (fun (p, i, _, _) (q, j, _, _) ->
        if p = q then compare i j else priority s p q)
  in
  List.iter (fun (price, lots) ->
      let excess = ref (wanted_at w s ~price - lots) in
      List.iter (fun (p, _, id, n) ->
          if p = price && !excess > 0 then begin
            change w id ~price ~lots:(max 0 (n - !excess));
            excess := !excess - n
          end) (List.rev orders)) prices;
  let needs () = List.map (fun (price, n) -> price, n - wanted_at w s ~price) prices in
  List.iter (fun (p, _, id, n) ->
      if not (List.mem_assoc p prices) then
        let needs = needs () in
        let fit k = List.find_opt (fun (_, q) -> q >= k) needs in
        let target = match fit n with None -> fit 1 | some -> some in
        match target with
        | None -> change w id ~price:p ~lots:0
        | Some (price, q) -> change w id ~price ~lots:(min n q)) orders;
  List.iter (fun (price, n) ->
      let lots = min n (capacity - could w s) in
      if lots > 0 then ignore (place w s ~price ~lots)) (needs ())

let update w ~limit =
  let bids = levels w.wants Buy and asks = levels w.wants Sell in
  w.wants <- [];
  if limit < no_limit then invalid_arg "limit";
  (match bids, asks with
   | (b, _) :: _, (a, _) :: _ when b >= a -> invalid_arg "crossed"
   | _ -> ());
  manage w limit Buy bids;
  manage w limit Sell asks
