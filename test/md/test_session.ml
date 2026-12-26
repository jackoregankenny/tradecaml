open Md
open Session

let check name ok = if not ok then failwith name

(* Keep the most recently cancelled handler of each kind. Call them even
   after cancellation, as if delivery had already been queued. *)
type alarm = { at : float; fire : unit -> unit }
type request = { reply : (Resync.t -> unit) -> unit; fail : string -> unit }

type world = {
  mutable now : float;
  mutable alarms : alarm list;
  mutable link : link option;
  mutable pending : request option;
  mutable old_link : link option;
  mutable old_request : request option;
  mutable old_timer : unit -> unit;
  mutable overlap : bool;
  mutable connects : int;
  mutable requests : int;
  mutable on_connect : link -> unit;
  mutable on_fetch : request -> unit;
  depth : Depth.t;
  tape : Trades.t;
}

let world () =
  { now = 0.; alarms = []; link = None; pending = None; old_link = None; old_request = None;
    old_timer = ignore; overlap = false; connects = 0; requests = 0; on_connect = ignore; on_fetch = ignore;
    depth = Depth.create (); tape = Trades.create () }

let clock w =
  let after delay fire =
    let alarm = { at = w.now +. delay; fire } in
    w.alarms <- alarm :: w.alarms;
    fun () ->
      w.old_timer <- fire;
      w.alarms <- List.filter (fun a -> a != alarm) w.alarms
  in
  { after; now = (fun () -> w.now); random = (fun () -> 0.) }

let advance w seconds =
  let target = w.now +. seconds in
  let rec tick budget =
    check "timer spin" (budget > 0);
    match List.sort (fun a b -> Float.compare a.at b.at) w.alarms with
    | a :: rest when a.at <= target ->
        w.alarms <- rest;
        w.now <- a.at;
        a.fire ();
        tick (budget - 1)
    | _ -> w.now <- target
  in
  tick 100

let venue ?(stream = false) w =
  let connect l =
    if Option.is_some w.link then w.overlap <- true;
    w.connects <- w.connects + 1;
    w.link <- Some l;
    w.on_connect l;
    fun () ->
      w.old_link <- Some l;
      w.link <- None;
      l.closed "disconnect echoed"
  in
  let fetch reply fail =
    if Option.is_some w.pending then w.overlap <- true;
    w.requests <- w.requests + 1;
    let r = { reply; fail } in
    w.pending <- Some r;
    w.on_fetch r;
    fun () ->
      w.old_request <- Some r;
      w.pending <- None;
      fail "cancel echoed"
  in
  { connect; snapshot = if stream then None else Some fetch }

let make ?stream ?(max_attempts = max_int) w =
  let retry = Retry.policy ~base:1. ~cap:4. ~max_attempts () in
  create ~retry ~stale_after:3. ~snapshot_timeout:5. (clock w) (venue ?stream w) ~depth:w.depth ~tape:w.tape

let link w = Option.get w.link
let pending w = Option.get w.pending
let image seq feed =
  Resync.snapshot feed ~seq;
  Resync.level feed Bid ~price:1 ~size:seq;
  Resync.commit feed

let stopped w s =
  check "stopped" (status s == Stopped);
  check "resources after stop" (Option.is_none w.link && Option.is_none w.pending && List.is_empty w.alarms)

let waiting w s delay why =
  match status s with
  | Waiting { reason; until } ->
      check "reason" (String.equal reason why);
      check "backoff" (until = w.now +. delay)
  | _ -> failwith "expected backoff"

let late w s =
  let before = status s and version = Depth.version w.depth and tape = Trades.version w.tape in
  let alarms = w.alarms and connects = w.connects and requests = w.requests in
  let ran = ref false in
  let poison _ = ran := true in
  Option.iter (fun (l : link) ->
      l.opened (); l.heard (); l.book poison; l.trades poison; l.closed "zombie") w.old_link;
  Option.iter (fun r -> r.reply poison; r.fail "zombie") w.old_request;
  w.old_timer ();
  check "late decoder" (not !ran);
  check "late state change" (before == status s && Depth.version w.depth = version && Trades.version w.tape = tape);
  check "late work" (w.alarms == alarms && w.connects = connects && w.requests = requests)

let backoff () =
  let w = world () in
  let s = make ~max_attempts:2 w in
  w.on_connect <- (fun l -> l.opened (); l.closed "flap");
  start s;
  waiting w s 1. "flap";
  start s;
  advance w 1.;
  waiting w s 2. "flap";
  advance w 2.;
  check "gave up" (match status s with Failed "flap" -> true | _ -> false);
  check "failed cleanup" (List.is_empty w.alarms && Option.is_none w.link && Option.is_none w.pending);
  w.on_connect <- (fun l -> l.opened ());
  w.on_fetch <- (fun r -> r.reply (image 1));
  start s;
  check "sync callbacks" (status s == Live);
  (link w).closed "instant";
  waiting w s 1. "instant";
  advance w 1.;
  (link w).closed "instant";
  waiting w s 2. "instant";
  advance w 2.;
  advance w 2.; (link w).heard ();
  advance w 1.; (link w).heard ();
  (link w).closed "stable";
  waiting w s 1. "stable";
  stop s;
  stopped w s

let silence () =
  let w = world () in
  let s = make w in
  start s;
  advance w 3.;
  check "stalled handshake" (status s == Stale);
  advance w 3.;
  waiting w s 1. "silent connection";
  advance w 1.;
  (link w).opened ();
  advance w 3.;
  check "silent while syncing" (status s == Stale);
  (pending w).reply (image 2);
  check "REST does not freshen" (status s == Stale);
  (link w).heard ();
  check "heartbeat" (status s == Live);
  advance w 2.;
  (link w).trades ignore;
  advance w 2.;
  check "trade freshens" (status s == Live);
  advance w 1.;
  check "stale" (status s == Stale);
  advance w 3.;
  waiting w s 2. "silent connection";
  stop s;
  start s;
  (link w).opened ();
  check "restart requires new image" (status s == Syncing && Option.is_some w.pending);
  (pending w).reply (image 2);
  w.now <- w.now +. 3.;
  check "timer not yet delivered" (status s == Stale);
  stop s;
  stopped w s

let snapshots () =
  let w = world () in
  let s = make w in
  start s;
  (link w).opened ();
  (link w).book (fun b -> Resync.diff b ~first:4 ~last:4; Resync.commit b);
  (pending w).reply (image 1);
  check "insufficient" (status s == Syncing && Option.is_none w.pending);
  advance w 1.;
  check "refetch" (w.requests = 2);
  late w s;
  advance w 1.; (link w).heard ();
  advance w 2.; (link w).heard ();
  advance w 1.;
  waiting w s 1. "snapshot timeout";
  advance w 1.;
  (link w).opened ();
  late w s;
  (pending w).fail "unavailable";
  waiting w s 2. "unavailable";
  advance w 2.;
  (link w).opened ();
  (pending w).reply (fun b -> image 2 b; failwith "bad image");
  waiting w s 4. "bad image";
  stop s;
  stopped w s

let replacement () =
  let w = world () in
  let s = make w in
  start s;
  (link w).opened ();
  (pending w).reply (image 1);
  (link w).book (fun b ->
      Resync.diff b ~first:3 ~last:3;
      Resync.level b Ask ~price:2 ~size:4;
      Resync.commit b);
  check "gap hides book" (status s == Syncing && w.requests = 2);
  late w s;
  (pending w).reply (image 2);
  check "replay on same link" (status s == Live && Depth.size w.depth Bid 1 = 2 && Depth.size w.depth Ask 2 = 4);
  (link w).closed "lost";
  advance w 1.;
  (link w).opened ();
  (pending w).reply (image 4);
  advance w 2.;
  late w s;
  advance w 1.;
  check "dead stream cannot freshen" (status s == Stale);
  stop s;
  stopped w s

let reentrant () =
  let w = world () in
  let s = make ~stream:true w in
  w.on_connect <- (fun l -> l.opened (); l.book (image 10));
  on_status s (function Connecting -> stop s | _ -> ());
  start s;
  stopped w s;
  check "no dial after stop" (w.connects = 0);
  on_status s (function Syncing -> stop s | _ -> ());
  start s;
  stopped w s;
  check "queued image suppressed" (Depth.count w.depth Bid = 0);
  let live = ref 0 in
  on_status s (function
      | Live -> incr live; if !live = 1 then (stop s; start s)
      | _ -> ());
  start s;
  check "observer restart" (!live = 2 && status s == Live);
  (link w).book (fun b ->
      Resync.diff b ~first:11 ~last:11;
      stop s; start s;
      Resync.level b Bid ~price:1 ~size:999;
      Resync.commit b;
      failwith "obsolete");
  check "decoder restart" (!live = 3 && status s == Live && Depth.size w.depth Bid 1 = 10);
  let visible = ref false in
  (link w).book (fun b ->
      Resync.diff b ~first:11 ~last:11;
      Resync.level b Bid ~price:1 ~size:999;
      visible := status s == Live;
      invalid_arg "partial");
  check "writing in place" (not !visible);
  waiting w s 1. "partial";
  advance w 1.;
  (link w).trades (fun _ -> failwith "bad trade");
  waiting w s 2. "bad trade";
  check "no overlapping resources" (not w.overlap);
  stop s;
  stopped w s

let durations () =
  let w = world () in
  let invalid stale_after snapshot_timeout =
    match create ~stale_after ~snapshot_timeout (clock w) (venue w) ~depth:w.depth ~tape:w.tape with
    | exception Invalid_argument _ -> true
    | _ -> false
  in
  List.iter (fun x -> check "duration" (invalid x 1. && invalid 1. x)) [0.; -1.; nan; infinity; neg_infinity]

let () =
  durations ();
  backoff ();
  silence ();
  snapshots ();
  replacement ();
  reentrant ()

(* Full copies of six independent queues. Only the wire generator knows
   which price changed. The checker uses the sequence actually published
   after replay, never the number on the most recent packet. *)
let side i = if i < 3 then Depth.Bid else Ask
let price i = 100 + i

let agrees depth sizes =
  let bids = ref 0 and asks = ref 0 and ok = ref true in
  Array.iteri (fun i size ->
      if size > 0 then incr (if i < 3 then bids else asks);
      if Depth.size depth (side i) (price i) <> size then ok := false) sizes;
  !ok && Depth.count depth Bid = !bids && Depth.count depth Ask = !asks

let schedules stream =
  let w = world () in
  let s = make ~stream w in
  (* The same schedules in native and 32-bit JS, without linking Random. *)
  let seed = ref 17 in
  let pick n =
    seed := ((!seed * 1664525) + 1013904223) land 0x3fffffff;
    (!seed lsr 8) mod n
  in
  let history = Array.make 128 [||] and changed = Array.make 128 0 in
  let seq = ref 0 and published = ref (-1) and trades = ref 0 in
  let next () =
    let i = pick 6 and sizes = Array.copy history.(!seq) in
    sizes.(i) <- pick 5;
    incr seq;
    history.(!seq) <- sizes;
    changed.(!seq) <- i
  in
  let commit b =
    Resync.commit b;
    published := if Resync.synced b then Resync.seq b else -1
  in
  let snapshot n b =
    Resync.snapshot b ~seq:n;
    Array.iteri (fun i size ->
        if size > 0 then Resync.level b (side i) ~price:(price i) ~size) history.(n);
    commit b
  in
  let diff n b =
    let i = changed.(n) in
    Resync.diff b ~first:n ~last:n;
    Resync.level b (side i) ~price:(price i) ~size:history.(n).(i);
    commit b
  in
  let trade tape =
    Trades.append tape ~time:w.now ~price:100. ~size:1. ~side:Buy;
    incr trades
  in
  let correct () = !published >= 0 && !published <= !seq && agrees w.depth history.(!published) in
  let bad_notification = ref false and interrupt = ref false in
  on_status s (fun state ->
      if state == Live && not (correct ()) then bad_notification := true;
      if !interrupt then begin
        interrupt := false;
        stop s;
        if pick 2 = 0 then start s
      end);
  let verify () =
    late w s;
    check "overlap" (not w.overlap);
    check "tape" (Trades.length w.tape = !trades);
    check "published a wrong book" (not !bad_notification);
    match status s with
    | Stopped -> stopped w s
    | Failed _ -> failwith "unlimited retry"
    | Waiting _ -> check "waiting resources" (Option.is_none w.link && Option.is_none w.pending)
    | Live ->
        check "wrong book" (correct ());
        check "live resources" (Option.is_some w.link && Option.is_none w.pending)
    | Connecting | Syncing | Stale -> check "missing link" (Option.is_some w.link)
  in
  let step () =
    let send f = Option.iter f w.link in
    let reply f = Option.iter f w.pending in
    match pick 32 with
    | 0 -> stop s
    | 1 -> start s
    | 2 -> stop s; start s
    | 3 -> send (fun l -> l.closed "drop")
    | 4 -> send (fun l -> l.trades (fun _ -> failwith "trade"))
    | 5 -> send (fun l -> l.book (fun b ->
        Resync.diff b ~first:(!seq + 1) ~last:(!seq + 1);
        Resync.level b Bid ~price:100 ~size:99;
        failwith "truncated"))
    | 6 -> send (fun l -> l.book (fun _ -> stop s; start s))
    | 7 -> reply (fun r -> r.fail "fetch")
    | 8 -> reply (fun r -> r.reply (fun _ -> failwith "image"))
    | 9 -> interrupt := true
    | 10 | 11 -> send (fun l -> l.heard ())
    | 12 | 13 -> send (fun l -> l.trades trade)
    | 14 -> next () (* lost *)
    | 15 when !seq > 0 -> send (fun l -> l.book (diff (1 + pick !seq)))
    | 16 | 17 | 18 | 19 -> next (); send (fun l -> l.book (diff !seq))
    | 20 | 21 | 22 -> send (fun l -> l.opened ())
    | 23 | 24 | 25 | 26 ->
        let n = if pick 2 = 0 then !seq else pick (!seq + 1) in
        if stream then send (fun l -> l.book (snapshot n))
        else reply (fun r -> r.reply (snapshot n))
    | _ -> advance w (float_of_int (pick 9))
  in
  for _ = 1 to 2000 do
    seq := 0;
    history.(0) <- Array.make 6 1;
    published := -1;
    start s;
    for _ = 1 to 100 do step (); verify () done;
    (* Once delivery is reliable, even an outstanding lost request must
       recover within its five seconds plus at most four of backoff. *)
    interrupt := false;
    let lost = w.pending in
    start s;
    next ();
    for _ = 0 to 9 do
      Option.iter (fun (l : link) ->
          l.opened ();
          l.book (diff !seq);
          if stream then l.book (snapshot !seq)) w.link;
      if w.pending != lost then Option.iter (fun r -> r.reply (snapshot !seq)) w.pending;
      verify ();
      advance w 1.;
      verify ()
    done;
    check "bounded recovery" (status s == Live && !published = !seq && correct ());
    stop s;
    verify ()
  done

let () =
  schedules false;
  schedules true;
  print_endline "session: 4,000 schedules passed"

let spot () =
  let w = world () in
  let s = make w in
  start s;
  (link w).opened ();
  let module Spot = Binance_spot in
  let instrument = Instrument.make ~symbol:"X" ~tick:0.5 ~lot:0.1 () in
  let a = Spot.subscribe instrument (link w) in
  let reply lastUpdateId =
    (pending w).reply (Spot.snapshot a { lastUpdateId; bids = ["10", "0.5"]; asks = ["11", "1.2"] })
  in
  Spot.depth a { first = 10; u = 11; b = ["10", "0.2"]; a = [] };
  reply 9;
  check "S = U - 1" (status s == Syncing);
  advance w 1.;
  Spot.depth a { first = 12; u = 14; b = ["10", "0.7"]; a = ["11", "0"] };
  reply 11;
  check "first survivor must contain S" (status s == Syncing);
  advance w 2.;
  reply 13;
  check "bridge" (status s == Live && Depth.size w.depth Bid 20 = 7 && Depth.count w.depth Ask = 0);
  Spot.depth a { first = 15; u = 15; b = []; a = ["10.5", "1.1"] };
  check "adjacent after bridge" (Depth.size w.depth Ask 21 = 11);
  Spot.trade a { time_ms = 1500.; p = "10.5"; q = "1.1"; m = true };
  Spot.trade a { time_ms = 1500.; p = "10"; q = "0.2"; m = false };
  check "aggressor" (Trades.side w.tape 0 == Sell && Trades.side w.tape 1 == Buy
                     && Trades.time w.tape 0 = 1.5 && Trades.price w.tape 0 = 10.5 && Trades.size w.tape 1 = 0.2);
  Spot.depth a { first = 17; u = 18; b = []; a = [] };
  waiting w s 1. "depth gap";
  stop s

let incremental () =
  let w = world () in
  let s = make ~stream:true w in
  let instrument = Instrument.make ~symbol:"X" ~tick:1. () in
  let subscribe () =
    start s;
    (link w).opened ();
    let receive = Okx_books.receive instrument (link w) in
    receive { action = "snapshot"; prevSeqId = -1; seqId = 10; bids = ["100", "3", "0", "2"]; asks = [] };
    receive { action = "update"; prevSeqId = 10; seqId = 15;
              bids = ["100", "0", "0", "0"]; asks = ["101", "5", "0", "1"] };
    check "linked update" (status s == Live && Depth.count w.depth Bid = 0 && Depth.size w.depth Ask 101 = 5);
    advance w 2.;
    receive { action = "update"; prevSeqId = 15; seqId = 15; bids = []; asks = [] };
    advance w 2.;
    check "empty repeat" (status s == Live && w.requests = 0);
    receive
  in
  let receive = subscribe () in
  receive { action = "update"; prevSeqId = 14; seqId = 20; bids = []; asks = [] };
  waiting w s 1. "missing predecessor";
  stop s;
  let receive = subscribe () in
  receive { action = "update"; prevSeqId = 15; seqId = 3; bids = []; asks = [] };
  waiting w s 1. "sequence reset";
  stop s

let () = spot (); incremental ()
