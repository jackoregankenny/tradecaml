(* The order book against a naive one: a list of resting orders, matched
   by sorting. Random order streams must give the same fills, trades and
   book after every operation. *)
open Tradecaml

type o = { id : int; buy : bool; price : int; mutable qty : int; seq : int }

type naive = { mutable book : o list; mutable seq : int; mutable trades : (int * int * int * int) list }

let fresh () = { book = []; seq = 0; trades = [] }
let crosses ~buy ~limit (m : o) = m.buy <> buy && if buy then m.price <= limit else m.price >= limit

(* Best price first, then oldest. *)
let priority ~buy a b = if a.price <> b.price then (if buy then compare a.price b.price else compare b.price a.price) else compare a.seq b.seq

let take n ~id ~buy ~limit ~qty =
  let makers = List.sort (priority ~buy) (List.filter (crosses ~buy ~limit) n.book) in
  let rem = ref qty in
  List.iter
    (fun m ->
      if !rem > 0 then begin
        let f = min !rem m.qty in
        n.trades <- (id, m.id, m.price, f) :: n.trades;
        m.qty <- m.qty - f;
        rem := !rem - f
      end)
    makers;
  n.book <- List.filter (fun m -> m.qty > 0) n.book;
  qty - !rem

let rest n ~id ~buy ~price ~qty =
  n.seq <- n.seq + 1;
  n.book <- n.book @ [ { id; buy; price; qty; seq = n.seq } ]

let limit n ~id ~buy ~price ~qty ~(tif : Lob.tif) =
  let avail = List.fold_left (fun a m -> if crosses ~buy ~limit:price m then a + m.qty else a) 0 n.book in
  match tif with
  | Fok when avail < qty -> 0
  | Day ->
      let f = take n ~id ~buy ~limit:price ~qty in
      if f < qty then rest n ~id ~buy ~price ~qty:(qty - f);
      f
  | Ioc | Fok -> take n ~id ~buy ~limit:price ~qty

let find n id = List.find_opt (fun m -> m.id = id) n.book
let drop n id = n.book <- List.filter (fun m -> m.id <> id) n.book

let amend n ~id ~price ~qty =
  match find n id with
  | None -> 0
  | Some _ when qty <= 0 -> drop n id; 0
  | Some m when price = m.price && qty <= m.qty -> m.qty <- qty; 0
  | Some m -> drop n id; limit n ~id ~buy:m.buy ~price ~qty ~tif:Day

let levels n ~buy =
  List.sort_uniq (fun a b -> if buy then compare b a else compare a b)
    (List.filter_map (fun m -> if m.buy = buy then Some m.price else None) n.book)

type op =
  | Limit of bool * int * int * Lob.tif
  | Market of bool * int
  | Cancel of int
  | Amend of int * int * int

let gen_op =
  let open QCheck.Gen in
  let price = oneof_weighted [ (20, int_range 90 110); (1, int_range (-3000) 5000) ] in
  let qty = int_range 1 40 in
  oneof_weighted
    [ (8, map4 (fun b p q t -> Limit (b, p, q, t)) bool price qty
            (oneof_weighted [ (6, return Lob.Day); (1, return Lob.Ioc); (1, return Lob.Fok) ]));
      (1, map2 (fun b q -> Market (b, q)) bool qty);
      (3, map (fun k -> Cancel k) (int_range 0 400));
      (2, map3 (fun k p q -> Amend (k, p, q)) (int_range 0 400) price (int_range (-2) 40)) ]

let side b = if b then Lob.Buy else Lob.Sell

let show = function
  | Limit (b, p, q, t) -> Printf.sprintf "limit %s %d@%d %s" (if b then "buy" else "sell") q p (match t with Lob.Day -> "day" | Ioc -> "ioc" | Fok -> "fok")
  | Market (b, q) -> Printf.sprintf "market %s %d" (if b then "buy" else "sell") q
  | Cancel k -> Printf.sprintf "cancel %d" k
  | Amend (k, p, q) -> Printf.sprintf "amend %d to %d@%d" k q p

let agree (b : Lob.t) (n : naive) =
  let trades = List.rev n.trades in
  let ours = List.init (Lob.trades b) (fun k -> (Lob.trade_taker b k, Lob.trade_maker b k, Lob.trade_price b k, Lob.trade_qty b k)) in
  let bids = levels n ~buy:true and asks = levels n ~buy:false in
  let first l d = match l with x :: _ -> x | [] -> d in
  let depth_ok buy =
    List.for_all
      (fun p ->
        Lob.depth b (side buy) p
        = List.fold_left (fun a m -> if m.buy = buy && m.price = p then a + m.qty else a) 0 n.book)
      (levels n ~buy)
  in
  let level_ok buy l d = List.for_all (fun k -> Lob.level b (side buy) k = (match List.nth_opt l k with Some p -> p | None -> d)) [ 0; 1; 2; 5 ] in
  ours = trades
  && Lob.best_bid b = first bids min_int
  && Lob.best_ask b = first asks max_int
  && Lob.orders b = List.length n.book
  && List.for_all (fun m -> Lob.resting b m.id = m.qty) n.book
  && depth_ok true && depth_ok false
  && level_ok true bids min_int && level_ok false asks max_int

let matches_naive =
  let count, size =
    match Sys.getenv_opt "LOB_SMALL" with Some _ -> (20, 30) | None -> (300, 400)
  in
  QCheck.Test.make ~count ~name:"lob: random order streams match a naive book"
    QCheck.(pair (int_range 0 1) (make Gen.(list_size (int_range 1 size) gen_op)))
    (fun (small, ops) ->
      let b = Lob.create ~orders:(if small = 0 then 16 else 4096) () and n = fresh () in
      let next = ref 0 in
      List.for_all
        (fun op ->
          Lob.clear_trades b;
          n.trades <- [];
          if Option.is_some (Sys.getenv_opt "LOB_TRACE") then prerr_endline (show op);
          let ours, theirs =
            match op with
            | Limit (buy, price, qty, tif) ->
                incr next;
                (Lob.limit b ~id:!next ~side:(side buy) ~price ~qty ~tif, limit n ~id:!next ~buy ~price ~qty ~tif)
            | Market (buy, qty) ->
                incr next;
                (Lob.market b ~id:!next ~side:(side buy) ~qty, take n ~id:!next ~buy ~limit:(if buy then max_int else min_int) ~qty)
            | Cancel k ->
                let r = Option.is_some (find n k) in
                drop n k;
                ((if Lob.cancel b ~id:k then 1 else 0), if r then 1 else 0)
            | Amend (k, price, qty) -> (Lob.amend b ~id:k ~price ~qty, amend n ~id:k ~price ~qty)
          in
          ours = theirs && agree b n
          || QCheck.Test.fail_reportf "%s: ours %d, naive %d, %d trades vs %d; book %s" (show op) ours theirs
               (Lob.trades b) (List.length n.trades)
               (String.concat " " (List.map (fun m -> Printf.sprintf "%d:%s%d@%d" m.id (if m.buy then "B" else "S") m.qty m.price) n.book)))
        ops)

(* Limits at the ends of the int range mean "any price"; a fill-or-kill's
   availability check must not overflow on them. *)
let fok_extreme_limits =
  QCheck.Test.make ~count:200 ~name:"lob: fill-or-kill at extreme limits"
    QCheck.(triple bool (int_range (-2000) 20000) (int_range 1 20))
    (fun (buy, price, qty) ->
      (* Shrinking leaves the range, and a zero quantity raises: that would hide the failure. *)
      QCheck.assume (qty > 0);
      let b = Lob.create () in
      ignore (Lob.limit b ~id:1 ~side:(side (not buy)) ~price ~qty:10 ~tif:Day);
      let any, never = if buy then (max_int, min_int) else (min_int, max_int) in
      let none = Lob.limit b ~id:2 ~side:(side buy) ~price:never ~qty ~tif:Fok in
      let got = Lob.limit b ~id:3 ~side:(side buy) ~price:any ~qty ~tif:Fok in
      none = 0 && got = if qty <= 10 then qty else 0)

let () = QCheck_base_runner.run_tests_main [ matches_naive; fok_extreme_limits ]
