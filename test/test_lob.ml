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

let find n id = List.find_opt (fun m -> m.id = id) n.book
let drop n id = n.book <- List.filter (fun m -> m.id <> id) n.book

let check_day n ~id ~buy ~price ~qty =
  if price = min_int || price = max_int then invalid_arg "price";
  let others =
    List.fold_left (fun sum m -> if m.id <> id && m.buy = buy && m.price = price then sum + m.qty else sum) 0 n.book
  in
  if qty > max_int - others then invalid_arg "depth"

let limit n ~id ~buy ~price ~qty ~(tif : Lob.tif) =
  if qty <= 0 || Option.is_some (find n id) then invalid_arg "order";
  let need = List.fold_left (fun a m -> if crosses ~buy ~limit:price m then Int.max 0 (a - m.qty) else a) qty n.book in
  match tif with
  | Fok when need > 0 -> 0
  | Day ->
      check_day n ~id ~buy ~price ~qty;
      let f = take n ~id ~buy ~limit:price ~qty in
      if f < qty then rest n ~id ~buy ~price ~qty:(qty - f);
      f
  | Ioc | Fok -> take n ~id ~buy ~limit:price ~qty

let amend n ~id ~price ~qty =
  match find n id with
  | None -> 0
  | Some _ when qty <= 0 -> drop n id; 0
  | Some m when price = m.price && qty <= m.qty -> m.qty <- qty; 0
  | Some m ->
      check_day n ~id ~buy:m.buy ~price ~qty;
      drop n id;
      limit n ~id ~buy:m.buy ~price ~qty ~tif:Day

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
  let price =
    oneof_weighted
      [ (12, int_range 90 110); (4, int_range (-100_000_000) 100_000_000);
        (4, oneof_list [ min_int; min_int + 1; max_int - 1; max_int; -16; -1; 0; 15; 16 ]) ]
  in
  let qty = oneof_weighted [ (20, int_range 1 40); (1, return max_int); (1, int_range (-2) 0) ] in
  let id = oneof_weighted [ (3, int_range 1 100); (1, oneof_list [ min_int; max_int; 0 ]) ] in
  oneof_weighted
    [ (8, map4 (fun b p q t -> Limit (b, p, q, t)) bool price qty
            (oneof_weighted [ (6, return Lob.Day); (1, return Lob.Ioc); (1, return Lob.Fok) ]));
      (1, map2 (fun b q -> Market (b, q)) bool qty);
      (3, map (fun k -> Cancel k) id);
      (2, map3 (fun k p q -> Amend (k, p, q)) id price qty) ]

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
  let level_ok buy l d =
    let rec check k = function
      | [] -> Lob.level b (side buy) k = d
      | p :: rest -> Lob.level b (side buy) k = p && Lob.depth b (side (not buy)) p = 0 && check (k + 1) rest
    in
    check 0 l
  in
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
      let fresh_id () =
        incr next;
        match !next mod 16 with 1 -> min_int | 2 -> 0 | 3 -> max_int | _ -> !next
      in
      let result f = match f () with exception Invalid_argument _ -> -1 | filled -> filled in
      List.for_all
        (fun op ->
          if Lob.trades b > 20 then (Lob.clear_trades b; n.trades <- []);
          if Option.is_some (Sys.getenv_opt "LOB_TRACE") then prerr_endline (show op);
          let ours, theirs =
            match op with
            | Limit (buy, price, qty, tif) ->
                let id = fresh_id () in
                (result (fun () -> Lob.limit b ~id ~side:(side buy) ~price ~qty ~tif),
                 result (fun () -> limit n ~id ~buy ~price ~qty ~tif))
            | Market (buy, qty) ->
                let id = fresh_id () in
                (result (fun () -> Lob.market b ~id ~side:(side buy) ~qty),
                 result (fun () -> limit n ~id ~buy ~price:(if buy then max_int else min_int) ~qty ~tif:Ioc))
            | Cancel k ->
                let r = Option.is_some (find n k) in
                drop n k;
                ((if Lob.cancel b ~id:k then 1 else 0), if r then 1 else 0)
            | Amend (k, price, qty) ->
                (result (fun () -> Lob.amend b ~id:k ~price ~qty), result (fun () -> amend n ~id:k ~price ~qty))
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
      let price = if qty mod 2 = 0 then price else if buy then min_int + 1 else max_int - 1 in
      ignore (Lob.limit b ~id:1 ~side:(side (not buy)) ~price ~qty:10 ~tif:Day);
      let any, never = if buy then (max_int, min_int) else (min_int, max_int) in
      let none = Lob.limit b ~id:2 ~side:(side buy) ~price:never ~qty ~tif:Fok in
      let ioc = Lob.limit b ~id:4 ~side:(side buy) ~price:never ~qty ~tif:Ioc in
      let got = Lob.limit b ~id:3 ~side:(side buy) ~price:any ~qty ~tif:Fok in
      none = 0 && ioc = 0 && got = if qty <= 10 then qty else 0)

let invalid f = match f () with exception Invalid_argument _ -> true | _ -> false

(* These ids share a home in a small table. A key used as the empty
   marker used to let the second insert overwrite the first. *)
let id_collision =
  QCheck.Test.make ~count:1 ~name:"lob: min_int survives collisions, rehash and backward shift" QCheck.unit
    (fun () ->
      let b = Lob.create ~orders:16 () in
      let add id = ignore (Lob.limit b ~id ~side:Buy ~price:42 ~qty:1 ~tif:Day) in
      add min_int;
      add 0;
      assert (Lob.resting b min_int = 1 && Lob.resting b 0 = 1);
      assert (Lob.cancel b ~id:min_int && Lob.resting b 0 = 1 && Lob.resting b min_int = 0);
      add min_int;
      for i = 1 to 100 do add i done;
      Lob.cancel b ~id:0 && Lob.resting b min_int = 1 && Lob.cancel b ~id:min_int
      && not (Lob.cancel b ~id:min_int) && Lob.orders b = 100)

let atomic =
  QCheck.Test.make ~count:1 ~name:"lob: rejected orders preserve depth, trades and FIFO" QCheck.unit
    (fun () ->
      let b = Lob.create () in
      let sell id price qty = Lob.limit b ~id ~side:Sell ~price ~qty ~tif:Day in
      ignore (sell 1 50 2);
      ignore (sell 2 50 (max_int - 2));
      ignore (sell 3 60 2);
      ignore (Lob.market b ~id:4 ~side:Buy ~qty:1);
      assert (invalid (fun () -> Lob.amend b ~id:1 ~price:min_int ~qty:1));
      assert (invalid (fun () -> Lob.amend b ~id:1 ~price:50 ~qty:3));
      assert (invalid (fun () -> Lob.amend b ~id:3 ~price:50 ~qty:2));
      assert (invalid (fun () -> sell 5 50 2));
      assert (invalid (fun () -> Lob.limit b ~id:5 ~side:Buy ~price:max_int ~qty:1 ~tif:Day));
      assert (Lob.depth b Sell 50 = max_int - 1 && Lob.resting b 3 = 2 && Lob.trades b = 1);
      Lob.limit b ~id:5 ~side:Buy ~price:max_int ~qty:max_int ~tif:Fok = max_int
      && Lob.trades b = 4 && Lob.trade_maker b 1 = 1 && Lob.trade_maker b 2 = 2
      && Lob.trade_maker b 3 = 3 && Lob.resting b 3 = 1)

(* All prices alias the same cache entry. Remove interior pages, sweep
   the rest, then refill the empty side with different prices and ids. *)
let reuse =
  QCheck.Test.make ~count:1 ~name:"lob: reuse after sparse sweeps matches the model" QCheck.unit
    (fun () ->
      let b = Lob.create ~orders:16 () and n = fresh () in
      for round = 1 to 12 do
        let buy = round mod 2 = 0 in
        let submit id buy price qty tif =
          let filled = Lob.limit b ~id ~side:(side buy) ~price ~qty ~tif in
          assert (filled = limit n ~id ~buy ~price ~qty ~tif);
          assert (agree b n)
        in
        for i = 0 to 63 do
          submit (round * 64 + i) buy ((round * 64 + (i * 37 mod 64)) * 1024) 1 Lob.Day
        done;
        for i = 0 to 31 do
          let id = (round * 64) + (2 * i) in
          assert (Lob.cancel b ~id);
          drop n id;
          assert (agree b n)
        done;
        let any = if buy then min_int else max_int in
        submit min_int (not buy) any 33 Lob.Fok;
        submit max_int (not buy) any 32 Lob.Fok;
        assert (Lob.orders b = 0)
      done;
      Lob.clear_trades b;
      invalid (fun () -> Lob.trade_qty b 0) && invalid (fun () -> Lob.create ~orders:max_int ()))

let sparse_memory =
  QCheck.Test.make ~count:1 ~name:"lob: far prices and page reuse have bounded allocation" QCheck.unit
    (fun () ->
      let b = Lob.create ~orders:16 () in
      let add id side price = ignore (Lob.limit b ~id ~side ~price ~qty:1 ~tif:Day) in
      let before = Gc.allocated_bytes () in
      add 1 Buy 10_000;
      add 2 Sell 5_000_000;
      add 3 Buy (min_int + 1);
      add 4 Sell (max_int - 1);
      assert (Gc.allocated_bytes () -. before < 65_536.);
      assert (Lob.level b Buy 1 = min_int + 1 && Lob.level b Sell 1 = max_int - 1);
      let warm = Gc.allocated_bytes () in
      for i = 1 to 10_000 do
        assert (Lob.cancel b ~id:3 && Lob.cancel b ~id:4);
        add 3 Buy (-1024 * i);
        add 4 Sell (5_000_000 + (1024 * i))
      done;
      Gc.allocated_bytes () -. warm < 4096. && Lob.orders b = 4
      && Lob.cancel b ~id:1 && Lob.best_bid b = -10_240_000 && Lob.cancel b ~id:2 && Lob.best_ask b = 15_240_000)

let () = QCheck_base_runner.run_tests_main [ matches_naive; fok_extreme_limits; id_collision; atomic; reuse; sparse_memory ]
