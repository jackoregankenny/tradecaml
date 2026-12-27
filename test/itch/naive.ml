(* Each order object lives in its private queue and in all messages
   about it. [left] includes new orders in flight, [wanted] allows for
   pending cuts. Ghost's public book is shared by all runs. *)
open Ghost

type params = { depth : int; seed : int; delay : int; post_only : bool; limit : int }
type seen = { best_bid : int; best_ask : int }
type order = {
  mutable price : int;
  mutable arrived : int;  (* message that gave us our place at the exchange *)
  mutable target : int;   (* price wanted by the client *)
  mutable age : int;      (* message that last changed the target *)
  mutable newest : int option;  (* highest reference at arrival, None in flight *)
  mutable left : int;
  mutable wanted : int;
  mutable ahead : int;
}

type half = {
  side : Hindsight.side;
  mutable orders : order list;
  waiting : (int, int) Hashtbl.t;
  had : (int, int) Hashtbl.t; (* from the other side *)
}

type message = { serial : int; due : int; half : half; order : order; price : int; cut : int; reducing : bool }
type fill = int * Hindsight.side * int * int * bool

type run = {
  params : params;
  buy : half;
  sell : half;
  flight : message Queue.t;
  mutable added : int;
  mutable sent : int;
  mutable refused : int;
  mutable position : int;
  mutable cash : int;
  mutable log : fill list;
  mutable walks : int;
  mutable partial : int;
  mutable auctions : int;
  mutable late : int;
  mutable waited : int;
  mutable between : int;
  mutable blocked : int;
}

let create params =
  let half side = { side; orders = []; waiting = Hashtbl.create 32; had = Hashtbl.create 32 } in
  { params; buy = half Buy; sell = half Sell; flight = Queue.create ();
    added = 0; sent = 0; refused = 0; position = 0; cash = 0; log = []; walks = 0; partial = 0; auctions = 0; late = 0;
    waited = 0; between = 0; blocked = 0 }

let mix n =
  let open Pure in
  let n = (n lxor (n lsr 16)) * 0x45d9f3b in
  (n lxor (n lsr 16)) land max_int

let decide params event { best_bid; best_ask } position bid x ask y buy sell =
  let open Pure in
  let r = mix (event + params.seed * 1000003) in
  (* Occasional bursts of consecutive instructions among long rests. *)
  if (r mod 83 <> 0 && (event + params.seed) mod 1024 >= 40)
     || best_bid = min_int || best_ask = max_int || best_bid >= best_ask
  then bid, x, ask, y
  else
    let size n = match n mod 5 with 0 -> 1 | 1 -> 100 | _ -> 1 + n mod 5000 in
    let a = size (mix r) and b = size (mix (r + 1)) in
    let back = 100 * (1 + r mod 5) in
    let bid, x, ask, y =
      match (r lsr 12) mod 16 with
      | 0 -> bid, 0, ask, 0
      | 1 | 2 -> bid, x / 2, ask, y / 2
      | 3 | 4 -> bid, x + a, ask, y + b
      | 5 -> Int.max 1 (best_bid - back), a, best_ask + back, b
      | 6 | 7 -> best_ask + back, a, ask, 0
      | 8 | 9 -> bid, 0, Int.max 1 (best_bid - back), b
      | 12 | 13 -> best_bid, x + a, best_ask, y + b
      | _ -> best_bid, a, best_ask, b
    in
    let cap n room held = Int.max 0 (Int.min room (if held > 0 then n / 2 else n)) in
    bid, cap x buy position, ask, cap y sell (-position)

let layers params event { best_bid; best_ask } =
  let open Pure in
  let r = mix (event + params.seed * 1000003) in
  if (r mod 83 <> 0 && (event + params.seed) mod 1024 >= 40)
     || best_bid = min_int || best_ask = max_int || best_bid >= best_ask then None
  else
    let size n = 1 + mix n mod 2000 in
    let rec build i bids asks =
      if i = params.depth then Some (bids, asks)
      else
        let bid = best_bid - 100 * i and ask = best_ask + 100 * i in
        let bids = if bid < 1 || r mod 10 = 0 then bids else (bid, size (r + i)) :: bids in
        let asks = if r mod 10 = 1 then asks else (ask, size (r + params.depth + i)) :: asks in
        build (i + 1) bids asks
    in
    build 0 [] []

let view h limit held =
  let wanted, exposure = List.fold_left (fun (n, e) o -> n + o.wanted, e + o.left) (0, 0) h.orders in
  let empty = if h.side = Buy then min_int else max_int in
  let price = List.fold_left (fun p o -> if o.wanted > 0 && better h.side o.target p then o.target else p)
      empty h.orders in
  assert (held + exposure <= limit);
  price, wanted, limit - held - exposure + wanted

let priority side p q = if side = Hindsight.Buy then compare q p else compare p q

let send r time h prices =
  let post order price cut =
    let due = time + r.params.delay in
    r.sent <- r.sent + 1;
    let reducing = cut > 0 && cut < order.wanted in
    Queue.add { due; half = h; order; price; cut; reducing; serial = r.sent } r.flight;
    if price <> order.target then order.age <- r.sent;
    order.target <- price;
    order.wanted <- order.wanted - cut
  in
  let compare_orders a b =
    let c = priority h.side a.target b.target in
    if c <> 0 then c else compare a.age b.age
  in
  let orders = List.filter (fun o -> o.wanted > 0) h.orders |> List.sort compare_orders in
  let requests = List.filter (fun (p, q) -> p <> min_int && p <> max_int && q > 0) prices
                 |> List.sort (fun (p, _) (q, _) -> priority h.side p q) in
  let short = List.map (fun (p, n) ->
      let here = List.filter (fun o -> o.target = p) orders in
      let extra = ref (List.fold_left (fun x o -> x + o.wanted) (-n) here) in
      List.iter (fun o ->
          if !extra > 0 then begin
            let cut = min o.wanted !extra in
            post o p cut;
            extra := !extra - cut
          end) (List.rev here);
      p, ref (- !extra)) requests in
  List.iter (fun o ->
      if not (List.mem_assoc o.target requests) then
        let roomy, tight = List.filter (fun (_, n) -> !n > 0) short
                           |> List.partition (fun (_, n) -> !n >= o.wanted) in
        match roomy @ tight with
        | [] -> post o o.target o.wanted
        | (p, n) :: _ ->
            let keep = min o.wanted !n in
            n := !n - keep;
            post o p (o.wanted - keep)) orders;
  let held = if h.side = Buy then r.position else -r.position in
  let spare = ref (List.fold_left (fun n o -> n - o.left) (r.params.limit - held) h.orders) in
  List.iter (fun (price, n) ->
      let q = min !n !spare in
      if q > 0 then begin
        let o = { price; target = price; age = r.sent + 1; arrived = 0;
                  newest = None; left = q; wanted = q; ahead = 0 } in
        r.added <- r.added + 1;
        h.orders <- o :: h.orders;
        post o price 0;
        spare := !spare - q
      end) short

let fill r event h o price n taken =
  if not taken && n < o.left then r.partial <- r.partial + 1;
  o.left <- o.left - n;
  o.wanted <- max 0 (o.wanted - n);
  let change = if h.side = Buy then n else -n in
  r.position <- r.position + change;
  assert (abs r.position <= r.params.limit);
  r.cash <- r.cash - price * change;
  r.log <- match r.log with
    | (i, s, p, q, t) :: rest when i = event && s = h.side && p = price && t = taken ->
        (i, s, p, q + n, t) :: rest
    | log -> (event, h.side, price, n, taken) :: log

let prune h = h.orders <- List.filter (fun o -> o.left > 0) h.orders
let count table p = Option.value ~default:0 (Hashtbl.find_opt table p)
let gone h p = count h.had p
let shown q = Ints.fold (fun _ n sum -> sum + n) q 0

(* Only a removal can lower the running minimum. Look at the final
   queue, so a replacement at the same price is one atomic change. *)
let shrink book runs (old : Ghost.order) =
  let level = queue book old.side old.price in
  let q = lazy (shown level) in
  Array.iter (fun r ->
      if Ints.is_empty level then
        Hashtbl.remove (if old.side = Buy then r.buy else r.sell).waiting old.price;
      let h = if old.side = Buy then r.sell else r.buy in
      let n = gone h old.price in
      if n > 0 && Lazy.force q < n then Hashtbl.replace h.had old.price (Lazy.force q)) runs

let walk book h limit visit =
  let rec loop levels =
    match levels () with
    | Seq.Cons ((p, q), more) when not (better h.side p limit) ->
        if visit p (shown q) then loop more
    | _ -> ()
  in
  if book.matching then
    loop (if h.side = Buy then Ints.to_seq book.asks else Ints.to_rev_seq book.bids)

let waiting h price =
  Hashtbl.fold (fun p n most -> if better h.side price p then most else max n most) h.waiting 0

(* [more] have joined those waiting at [price], and anyone who arrives
   further down is behind them as well. *)
let remember book h price ~least more =
  let n = max least (waiting h price) + more in
  Hashtbl.filter_map_inplace (fun p n -> Some (if better h.side price p then n + more else n)) h.waiting;
  if n > 0 && not (Ints.is_empty (queue book h.side price)) then Hashtbl.replace h.waiting price n

let on_book h =
  List.filter (fun o -> o.newest <> None && o.left > 0) h.orders
  |> List.sort (fun (a : order) (b : order) ->
      let c = priority h.side a.price b.price in
      if c <> 0 then c else compare a.arrived b.arrived)

let reaches h e o = match o.newest with
  | None -> false
  | Some newest ->
      (match e.cross with Some p -> better h.side o.price p | None -> false)
      || (match e.offered with
          | Nothing -> false
          | One x -> x.side <> h.side && not (better h.side x.price o.price)
          | Reopened _ -> touched e h.side o.price)
      || (match e.trade with
          | Some { id; maker; at; late; _ } when maker.side = h.side ->
              (not late && better h.side o.price at) || (o.price = at && maker.price = at && id > newest)
          | _ -> false)

let passive book r event e h =
  if List.exists (reaches h e) h.orders then begin
    let orders = on_book h in
    let best = (List.hd orders).price and offers = ref [] in
    let offer p lots total =
      offers := (p, min lots (total - gone h p)) :: !offers
    in
    (match e.offered with
     | One o when o.side <> h.side && not (better h.side o.price best) ->
         offer o.price o.qty (shown (queue book o.side o.price))
     | Reopened _ -> walk book h best (fun p n -> offer p n n; true)
     | _ -> ());
    let fresh price =
      List.fold_left (fun sum (p, n) -> if better h.side p price then sum else sum + n) 0 !offers
    in
    (* What we trade in an auction is lost by somebody at its price. *)
    let worst = match e.cross, e.trade with
      | Some p, _ -> Some p
      | None, Some { maker; at; late; _ } when maker.side = h.side && (not late || at = maker.price) -> Some at
      | None, _ -> None
    in
    let used = ref 0 and displaced = ref 0 and people = ref 0 and gone_now = ref 0 in
    let changes = List.map (fun (o : order) ->
        let p = o.price and before = !used in
        (match worst with Some q when not (better h.side q p) -> displaced := o.ahead | _ -> ());
        let newest = Option.get o.newest in
        let makers = available newest h.side p { e with offered = Nothing } in
        let rest = fresh p in
        let room = makers - before - o.ahead in
        let n = min o.left (max 0 (room + rest)) in
        if before > makers + rest then r.between <- r.between + 1;
        if n < o.left && available newest h.side p e > before + o.ahead + n then r.blocked <- r.blocked + 1;
        if n > 0 then begin
          fill r event h o p n false;
          used := before + n
        end;
        (* Whoever is newly ahead takes what rested within this price, then us. *)
        let turn = max 0 (o.ahead - !people) + n in
        people := max !people o.ahead;
        gone_now := !gone_now + min turn (max 0 (rest - !gone_now));
        o, room, rest) orders in
    let gone_now = !gone_now in
    let left = ref gone_now in
    List.iter (fun (p, lots) ->
        let n = min lots !left in
        if n > 0 then Hashtbl.replace h.had p (gone h p + n);
        left := !left - n) (List.rev !offers);
    List.iter (fun (o, room, rest) ->
        o.ahead <- max 0 (-room - max rest gone_now)) changes;
    Option.iter (fun p ->
        remember book h p ~least:!displaced (max 0 (!used - gone_now))) worst;
    if !used > 0 then begin
      if e.cross <> None then r.auctions <- r.auctions + 1;
      prune h
    end
  end

let deliver (book : Ghost.t) r event { half = h; order = o; price; cut; reducing; serial; _ } =
  let was_live = o.left > 0 in
  if reducing && o.left > 0 && o.left < cut then r.late <- r.late + 1;
  o.left <- max 0 (o.left - cut);
  if was_live && o.ahead > 0 && (o.left = 0 || o.price <> price) then
    remember book h o.price ~least:o.ahead 0;
  if o.left > 0 && (o.newest = None || o.price <> price) then begin
    o.price <- price;
    o.arrived <- serial;
    let previous = List.fold_left (fun n x ->
        if x != o && not (better h.side price x.price) then x.ahead else n) 0 (on_book h) in
    o.ahead <- max previous (waiting h price);
    o.newest <- Some book.newest;
    let levels = ref 0 in
    walk book h price (fun p qty ->
        let n = min o.left (qty - gone h p) in
        if n > 0 then begin
          if r.params.post_only then begin
            r.refused <- r.refused + 1;
            o.left <- 0;
            o.wanted <- 0
          end else begin
            incr levels;
            fill r event h o p n true;
            Hashtbl.replace h.had p (gone h p + n)
          end
        end;
        o.left > 0);
    if o.left > 0 && o.ahead > 0 then r.waited <- r.waited + 1;
    if !levels > 1 then r.walks <- r.walks + 1
  end;
  if o.left = 0 then prune h

let arrive book event before r =
  while not (Queue.is_empty r.flight) && (Queue.peek r.flight).due < before do
    deliver book r event (Queue.take r.flight)
  done

let step book runs event m =
  let time = Itch.timestamp m in
  (* Orders due exactly now wait until the last message at this time. *)
  Array.iter (arrive book (event - 1) time) runs;
  let old = match Itch.kind m with
    | 'X' | 'D' | 'U' | 'E' | 'C' -> Some (Ints.find (Itch.order_id m) book.live)
    | _ -> None
  in
  let e = Ghost.step book m in
  Option.iter (shrink book runs) old;
  (* The strategy can see displayed orders during a halt but cannot take them. *)
  let seen =
    if book.matching then { best_bid = e.bid; best_ask = e.ask }
    else
      let best_bid = match Ints.max_binding_opt book.bids with None -> min_int | Some (p, _) -> p in
      let best_ask = match Ints.min_binding_opt book.asks with None -> max_int | Some (p, _) -> p in
      { best_bid; best_ask }
  in
  Array.iter (fun r ->
      if e.trade <> None || e.cross <> None || e.offered <> Nothing then begin
        passive book r event e r.buy;
        passive book r event e r.sell
      end;
      let limit = r.params.limit in
      assert (abs r.position <= limit);
      if r.params.depth > 1 then begin
        match layers r.params event seen with
        | None -> ()
        | Some (bids, asks) -> send r time r.buy bids; send r time r.sell asks
      end else begin
        let bid, x, buy = view r.buy limit r.position in
        let ask, y, sell = view r.sell limit (-r.position) in
        let b, u, a, v = decide r.params event seen r.position bid x ask y buy sell in
        if b <> bid || u <> x then send r time r.buy [b, u];
        if a <> ask || v <> y then send r time r.sell [a, v]
      end) runs

let closing book r =
  let h = if r.position > 0 then r.sell else r.buy in
  let last = ref (match r.log with [] -> 0 | (_, _, p, _, _) :: _ -> p) in
  let left = ref (abs r.position) and cost = ref 0 in
  if !left > 0 then walk book h (if h.side = Buy then max_int else min_int) (fun p qty ->
      let n = min !left (qty - gone h p) in
      if n > 0 then last := p;
      cost := !cost + p * n;
      left := !left - n;
      !left > 0);
  (!cost + !left * !last) * (if r.position > 0 then 1 else -1), !left
