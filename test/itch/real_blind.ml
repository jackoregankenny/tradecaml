open Naive

let strategy params =
  let open Pure in
  if params.depth > 1 then
    Blind.ladder ~start:(fun () -> ref ([], [])) (fun previous p quotes ->
        Blind.Quotes.limit quotes params.limit;
        let open Blind.Past in
        let changed = match layers params (event p) (seen p) with
          | None -> false
          | Some prices -> previous := prices; true
        in
        let rec emit buy = function
          | [] -> ()
          | (price, n) :: rest ->
              if buy then Blind.Quotes.bid quotes ~price ~lots:(if changed then n else bid_at p ~price)
              else Blind.Quotes.ask quotes ~price ~lots:(if changed then n else ask_at p ~price);
              emit buy rest
        in
        let bids, asks = !previous in
        emit true bids;
        emit false asks; ())
  else Blind.strategy ~start:(fun () -> ()) (fun () p ->
      let open Blind.Past in
      let limit = params.limit in
      let bid, bid_size, ask, ask_size =
        decide params (event p) (seen p) (position p) (bid p) (bid_size p) (ask p) (ask_size p)
          (can_buy p ~limit) (can_sell p ~limit)
      in
      #{ bid; bid_size; ask; ask_size })

let expected book r : Blind.Result.t =
  let bought = ref 0 and sold = ref 0 and taken = ref 0 and value = ref 0 and taken_value = ref 0 in
  List.iter (fun (_, side, p, n, take) ->
      if side = Hindsight.Buy then bought := !bought + n else sold := !sold + n;
      value := !value + p * n;
      if take then begin taken := !taken + n; taken_value := !taken_value + p * n end) r.log;
  let closing, unclosed = closing book r in
  { trades = List.length r.log; bought = !bought; sold = !sold; taken = !taken;
    value = float !value; taken_value = float !taken_value; sent = r.sent; refused = r.refused;
    cash = r.cash; closing; unclosed }

let summary (r : Blind.Result.t) =
  Printf.sprintf "trades %d bought %d sold %d taken %d value %.0f taken_value %.0f sent %d refused %d cash %d closing %d unclosed %d"
    r.trades r.bought r.sold r.taken r.value r.taken_value r.sent r.refused r.cash r.closing r.unclosed

let describe = function
  | None -> "none"
  | Some (i, s, p, n, t) ->
      Printf.sprintf "event %d %s %d at %d %s" i (if s = Hindsight.Buy then "buy" else "sell")
        n p (if t then "take" else "make")

let check name book day r =
  let { seed; delay; post_only; limit; depth } = r.params in
  let context = Printf.sprintf "%s seed %d delay %d post_only %b limit %d depth %d" name seed delay post_only limit depth in
  let log = Blind.Log.create () and want = expected book r in
  let got =
    try Blind.run ~log day ~delay ~post_only (strategy r.params)
    with exn -> failwith (context ^ ": " ^ Printexc.to_string exn)
  in
  let rec compare i prev rest =
    let open Blind.Log in
    let a = match rest with [] -> None | head :: _ -> Some head in
    let b = if i = length log then None else
        Some (event log i, side log i, price log i, lots log i, taken log i) in
    if a <> b || (a = None && want <> got) then begin
      let difference =
        if a = b then Printf.sprintf "all %d trades agree" i
        else Printf.sprintf "trade %d expected %s, got %s" i (describe a) (describe b)
      in
      failwith (Printf.sprintf "%s after %s\n%s\nexpected %s\ngot      %s"
                  context (describe prev) difference (summary want) (summary got))
    end;
    match rest with [] -> () | _ :: tail -> compare (i + 1) a tail
  in
  compare 0 None (List.rev r.log);
  got

let messages data f =
  let m = Itch.create data and off = ref 0 in
  while !off < Bigarray.Array1.dim data do
    (match Itch.decode m ~off:!off with Message -> () | _ -> failwith "bad frame");
    f m;
    off := Itch.next m
  done

let stocks = ref 0 and runs = ref 0 and orders = ref 0 and sent = ref 0 and trades = ref 0 and lots = ref 0
let walks = ref 0 and partial = ref 0 and refused = ref 0 and late = ref 0 and auctions = ref 0

let waited = ref 0 and between = ref 0 and blocked = ref 0 and short = ref 0

let stock data ~until locate name =
  let hindsight = Hindsight.create () in
  let recorder = Blind.Recorder.create hindsight and stock = Itch.Stock.create ~hindsight () in
  let book = Ghost.create () and event = ref 0 and time = ref 0 in
  let trials = Array.init 6 (fun i ->
      let delay = [|0; 5_000; 3_000_000|].(i / 2) in
      create { depth = [|1; 2; 3; 1; 4; 5|].(i); seed = locate * 6 + i; delay; post_only = i mod 2 = 1; limit = 3000 + 500 * i }) in
  messages data (fun m ->
      if Itch.locate m = locate && Itch.timestamp m < until then begin
        if Itch.Stock.apply stock m then begin
          let d = Md.Orders.depth (Itch.Stock.book stock) in
          Blind.Recorder.see recorder ~time:(Itch.timestamp m)
            { best_bid = Md.Depth.best_bid d; best_ask = Md.Depth.best_ask d }
        end;
        if String.contains "AFECXDUQH" (Itch.kind m) || (Itch.kind m = 'h' && Itch.halt_market m = 'Q') then begin
          step book trials !event m;
          time := Itch.timestamp m;
          incr event
        end
      end);
  let day = Blind.finish recorder in
  assert (!event > 0 && !event = Blind.Day.length day);
  if until <> max_int then assert (book.matching && not (Ghost.Ints.is_empty book.bids || Ghost.Ints.is_empty book.asks));
  Array.iter (fun r ->
      arrive book (!event - 1) (!time + 1) r;
      let result = check name book day r in
      incr runs;
      waited := !waited + r.waited;
      between := !between + r.between;
      blocked := !blocked + r.blocked;
      if result.unclosed > 0 then incr short;
      orders := !orders + r.added;
      sent := !sent + result.sent;
      trades := !trades + result.trades;
      lots := !lots + result.bought + result.sold;
      walks := !walks + r.walks;
      partial := !partial + r.partial;
      refused := !refused + result.refused;
      auctions := !auctions + r.auctions;
      late := !late + r.late) trials;
  Printf.printf "%-8s %8d events, %d runs\n%!" name !event (Array.length trials)

let file path =
  let data = Replay.map path and names = ref [] in
  messages data (fun m ->
      if Itch.kind m = 'R' then
        names := (Itch.locate m, String.trim (String.init 8 (Itch.stock m))) :: !names);
  assert (!names <> []);
  List.iter (fun (locate, name) ->
      incr stocks;
      stock data ~until:max_int locate name;
      (* Close against a live book too, before the end-of-day deletes. *)
      if name = "SPY" then stock data ~until:43_200_000_000_000 locate "SPY noon") !names

let () =
  let start = Unix.gettimeofday () in
  file Sys.argv.(1);
  file Sys.argv.(2);
  Printf.printf "Blind: %d stocks, %d runs, %d new orders, %d messages sent, %d trades, %d lots, \
                 %d multi-level takes, %d passive partial fills, %d refused orders, %d late reductions, \
                 %d auction fills in %.2fs\n%!"
    !stocks !runs !orders !sent !trades !lots !walks !partial !refused !late !auctions (Unix.gettimeofday () -. start);
  Printf.printf "%d orders joined behind displaced lots, %d displacements between orders, \
                 %d fills blocked by gone lots, %d runs unclosed\n%!" !waited !between !blocked !short;
  List.iter (fun n -> assert (!n > 0)) [waited; between; blocked; short; stocks; runs; orders; sent; trades; lots; walks; partial; refused; late; auctions]
