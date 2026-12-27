(* Each order object lives in its private queue and in all messages
   about it. [left] includes new orders in flight, [wanted] allows for
   pending cuts. Ghost's public book is shared by all runs. *)
open Ghost

type params = { seed : int; delay : int; post_only : bool; limit : int }
type seen = { best_bid : int; best_ask : int }
type order = {
  mutable price : int;
  mutable newest : int option;  (* highest reference at arrival, None in flight *)
  mutable left : int;
  mutable wanted : int;
}

type half = {
  side : Hindsight.side;
  mutable orders : order list;
  mutable quote : int;
  had : (int, int) Hashtbl.t; (* from the other side *)
}

type message = { due : int; half : half; order : order; price : int; cut : int; reducing : bool }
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
}

let create params =
  let half side quote = { side; orders = []; quote; had = Hashtbl.create 32 } in
  { params; buy = half Buy min_int; sell = half Sell max_int; flight = Queue.create ();
    added = 0; sent = 0; refused = 0; position = 0; cash = 0; log = []; walks = 0; partial = 0; auctions = 0; late = 0 }

let decide params event { best_bid; best_ask } position bid x ask y buy sell =
  let open Pure in
  let mix n =
    let n = (n lxor (n lsr 16)) * 0x45d9f3b in
    (n lxor (n lsr 16)) land max_int
  in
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
      match (r lsr 12) mod 12 with
      | 0 -> bid, 0, ask, 0
      | 1 | 2 -> bid, x / 2, ask, y / 2
      | 3 | 4 -> bid, x + a, ask, y + b
      | 5 -> Int.max 1 (best_bid - back), a, best_ask + back, b
      | 6 | 7 -> best_ask + back, a, ask, 0
      | 8 | 9 -> bid, 0, Int.max 1 (best_bid - back), b
      | _ -> best_bid, a, best_ask, b
    in
    let cap n room held = Int.max 0 (Int.min room (if held > 0 then n / 2 else n)) in
    bid, cap x buy position, ask, cap y sell (-position)

let view h limit held =
  let wanted, exposure = List.fold_left (fun (n, e) o -> n + o.wanted, e + o.left) (0, 0) h.orders in
  let price = if wanted > 0 then h.quote else if h.side = Buy then min_int else max_int in
  assert (held + exposure <= limit);
  price, wanted, limit - held - exposure + wanted

let send r time h price size =
  let post order cut =
    let due = time + r.params.delay in
    Queue.add { due; half = h; order; price; cut; reducing = cut > 0 && cut < order.wanted } r.flight;
    r.sent <- r.sent + 1
  in
  let more = ref (if price = min_int || price = max_int then 0 else size) in
  List.iter (fun o ->
      if o.wanted > 0 then begin
        let keep = min !more o.wanted in
        if price <> h.quote || keep < o.wanted then post o (o.wanted - keep);
        o.wanted <- keep;
        more := !more - keep
      end) h.orders;
  h.quote <- price;
  if !more > 0 then begin
    let o = { price; newest = None; left = !more; wanted = !more } in
    r.added <- r.added + 1;
    h.orders <- h.orders @ [o];
    post o 0
  end

let fill r event h o price n taken =
  if not taken && n < o.left then r.partial <- r.partial + 1;
  o.left <- o.left - n;
  o.wanted <- max 0 (o.wanted - n);
  let change = if h.side = Buy then n else -n in
  r.position <- r.position + change;
  r.cash <- r.cash - price * change;
  r.log <- match r.log with
    | (i, s, p, q, t) :: rest when i = event && s = h.side && p = price && t = taken ->
        (i, s, p, q + n, t) :: rest
    | log -> (event, h.side, price, n, taken) :: log

let prune h = h.orders <- List.filter (fun o -> o.left > 0) h.orders
let gone h p = Option.value ~default:0 (Hashtbl.find_opt h.had p)
let shown q = Ints.fold (fun _ n sum -> sum + n) q 0

(* Only a removal can lower the running minimum. Look at the final
   queue, so a replacement at the same price is one atomic change. *)
let shrink book runs (old : Ghost.order) =
  let q = lazy (shown (queue book old.side old.price)) in
  Array.iter (fun r ->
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

(* Each message is its own event. The lots reaching a younger order
   include any already spent on our older ones in this event. *)
let passive book r event e h =
  let used = ref 0 in
  let rec sweep (orders : order list) =
    match orders with
    | [] -> ()
    | o :: rest ->
        match o.newest with
        | None -> ()
        | Some newest ->
            let n = min o.left (available newest h.side o.price e - !used) in
            if n > 0 then begin
              fill r event h o o.price n false;
              used := !used + n;
              if o.left = 0 then sweep rest
            end
  in
  match h.orders with
  | [] -> ()
  | first :: _ ->
      sweep h.orders;
      if !used > 0 then begin
        if e.cross <> None then r.auctions <- r.auctions + 1;
        prune h;
        let remember p lots total =
          let n = min lots !used in
          Hashtbl.replace h.had p (min total (gone h p + n));
          used := !used - n;
          !used > 0
        in
        match e.offered with
        | One o when o.side <> h.side && not (better h.side o.price first.price) ->
            ignore (remember o.price o.qty (shown (queue book o.side o.price)))
        | Reopened _ -> walk book h first.price (fun p n -> remember p n n)
        | _ -> ()
      end

let deliver (book : Ghost.t) r event { half = h; order = o; price; cut; reducing; _ } =
  if reducing && o.left > 0 && o.left < cut then r.late <- r.late + 1;
  o.left <- max 0 (o.left - cut);
  if o.left > 0 && (o.newest = None || o.price <> price) then begin
    o.price <- price;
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
      let bid, x, buy = view r.buy limit r.position in
      let ask, y, sell = view r.sell limit (-r.position) in
      let b, u, a, v = decide r.params event seen r.position bid x ask y buy sell in
      if b <> bid || u <> x then send r time r.buy b u;
      if a <> ask || v <> y then send r time r.sell a v) runs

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
  (!cost + !left * !last) * (if r.position > 0 then 1 else -1)
