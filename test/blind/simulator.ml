open Hindsight
open Market

type view = {
  event : int;
  time : int;
  seen : seen;
  position : int;
  cash : int;
  bid : int;
  ask : int;
  buying : int;
  selling : int;
}

type quote = { id : int; price : int; root : int }
type request = New of quote | Replace of quote * quote | Cancel of quote
type message = { arrival : int64; side : side; request : request }

let run events data ~first ~stop ~post_only ~delay decide =
  let book = ref [] and flight = Queue.create () in
  let bid = ref None and ask = ref None in
  let client = function Buy -> bid | Sell -> ask in
  let sent = ref 0 and bought = ref 0 and sold = ref 0 and cash = ref 0 in
  let refused = ref 0 and taken = ref 0 and last = ref 0 in
  let trades = ref [] and views = ref [] in
  let send time side price empty =
    let current = client side in
    match !current with
    | None when price = empty -> ()
    | Some q when price = q.price -> ()
    | old ->
        incr sent;
        let id = - !sent in
        let request =
          match old with
          | None ->
              let q = { id; price; root = id } in
              current := Some q;
              New q
          | Some q when price = empty -> current := None; Cancel q
          | Some q ->
              let next = { q with id; price } in
              current := Some next;
              Replace (q, next)
        in
        let arrival = Int64.add (Int64.of_int time) (Int64.of_int delay) in
        Queue.add { arrival; side; request } flight
  in
  (* Only replacements descend from an order. A new order after a cancel
     has its own life even if the cancel never takes effect. *)
  let roots = Hashtbl.create 8 in
  let clear side root =
    match !(client side) with
    | Some q when q.root = root -> client side := None
    | _ -> ()
  in
  let trade e side price on_arrival =
    trades := (e, side, price, on_arrival) :: !trades;
    last := price;
    if on_arrival then incr taken;
    match side with
    | Buy -> incr bought; cash := !cash - price
    | Sell -> incr sold; cash := !cash + price
  in
  let deliver e { side; request; _ } =
    let enter q =
      let opposite = best book (match side with Buy -> Sell | Sell -> Buy) in
      if better side opposite q.price then begin
        Hashtbl.add roots q.id q.root;
        book := { id = q.id; price = q.price; born = e; side; qty = 1 } :: !book
      end else begin
        clear side q.root;
        if post_only then incr refused else trade e side opposite true
      end
    in
    match request with
    | New q -> enter q
    | Cancel q -> drop book q.id
    | Replace (old, q) ->
        if List.exists (fun (m : order) -> m.id = old.id) !book then begin
          drop book old.id;
          enter q
        end
  in
  let live side =
    List.length (List.filter (fun (m : order) -> m.id < 0 && m.side = side) !book)
    + Queue.fold (fun n m -> match m with { side = s; request = New _; _ } when s = side -> n + 1 | _ -> n) 0 flight
  in
  let price empty = function None -> empty | Some q -> q.price in
  for event = 0 to stop - 1 do
    let time, action = events.(event) in
    let fill (m : order) =
      clear m.side (Hashtbl.find roots m.id);
      trade event m.side m.price false
    in
    step ~fill book event action;
    if event >= first then begin
      let v = { event; time; seen = data.(event); position = !bought - !sold;
                cash = !cash; bid = price min_int !bid; ask = price max_int !ask;
                buying = live Buy; selling = live Sell } in
      views := v :: !views;
      let #(b, a) = decide v in
      send time Buy b min_int;
      send time Sell a max_int;
      while not (Queue.is_empty flight) &&
            (let { arrival; _ } = Queue.peek flight in
             if event + 1 = stop then arrival <= Int64.of_int time
             else arrival < Int64.of_int (fst events.(event + 1))) do
        deliver event (Queue.take flight)
      done
    end
  done;
  let mark =
    if !bought = !sold then 0
    else if !bought > !sold then (match best book Buy with p when p = min_int -> !last | p -> p)
    else (match best book Sell with p when p = max_int -> !last | p -> p)
  in
  let result : Blind.Result.t =
    { bought = !bought; sold = !sold; taken = !taken; refused = !refused;
      sent = !sent; cash = !cash; mark }
  in
  result, List.rev !trades, List.rev !views
