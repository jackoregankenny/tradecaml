(* The md library against naive models: Depth against two int maps, the
   tape's lower_bound against a linear scan, prepend against list
   concatenation, Instrument against round trips. *)
open Md
module Float_u = Colstore.Float_u
module M = Map.Make (Int)

(* ---- Depth ---- *)

(* The naive book: two maps, the span rule written directly (an insert
   [cap] or more behind the best is dropped; one that improves the best
   evicts what lies that far behind it), and every change as
   [(version, Some price)], or [(version, None)] for a clear or an
   eviction, newest first, back to version [floor]. [seen]: every price
   ever set, probed after each step so a size left behind shows up. *)
type naive = {
  mutable bids : int M.t; mutable asks : int M.t; cap : int;
  mutable version : int; mutable dropped : int; mutable history : (int * int option) list; mutable floor : int;
  seen : (int, unit) Hashtbl.t;
}

let fresh cap = { bids = M.empty; asks = M.empty; cap; version = 0; dropped = 0; history = []; floor = 0; seen = Hashtbl.create 64 }
let side_map n (s : Depth.side) = match s with Bid -> n.bids | Ask -> n.asks
let put_map n (s : Depth.side) m = match s with Bid -> n.bids <- m | Ask -> n.asks <- m
let dir (s : Depth.side) = match s with Bid -> -1 | Ask -> 1
let nsize n s p = Option.value ~default:0 (M.find_opt p (side_map n s))
let nbest n (s : Depth.side) = match s with Bid -> M.max_binding_opt n.bids | Ask -> M.min_binding_opt n.asks
let record n e = n.version <- n.version + 1; n.history <- (n.version, e) :: n.history

let far n s p = match nbest n s with Some (b, _) -> (p - b) * dir s >= n.cap | None -> false

let evict n s p =
  match nbest n s with
  | Some (b, _) when (p - b) * dir s < 0 ->
      let gone, kept = M.partition (fun q _ -> (q - p) * dir s >= n.cap) (side_map n s) in
      put_map n s kept;
      if not (M.is_empty gone) then (n.dropped <- n.dropped + M.cardinal gone; record n None)
  | _ -> ()

let nset n s p q =
  Hashtbl.replace n.seen p ();
  let old = nsize n s p in
  if old = 0 && q > 0 && far n s p then n.dropped <- n.dropped + 1
  else begin
    if old = 0 && q > 0 then evict n s p;
    if old <> q then (record n (Some p); put_map n s (if q = 0 then M.remove p (side_map n s) else M.add p q (side_map n s)))
  end

let nclear n =
  n.bids <- M.empty;
  n.asks <- M.empty;
  record n None

(* Prices best first. *)
let ordered n (s : Depth.side) =
  let ps = List.map fst (M.bindings (side_map n s)) in
  match s with Bid -> List.rev ps | Ask -> ps

let rec take k = function [] -> [] | x :: r -> if k <= 0 then [] else x :: take (k - 1) r
let sum n s ps = List.fold_left (fun a p -> a + M.find p (side_map n s)) 0 ps
let feq a b = (Float.is_nan a && Float.is_nan b) || Float.abs (a -. b) <= 1e-9 *. Float.max 1. (Float.abs a)

let first ps none = match ps with p :: _ -> p | [] -> none
let price_at ps k none = Option.value (List.nth_opt ps k) ~default:none
let float_ok d want = feq (Float_u.to_float d) want

let best_ok d n = Depth.best_bid d = first (ordered n Bid) min_int && Depth.best_ask d = first (ordered n Ask) max_int

(* [next] from each level, and from just better than the best. *)
let next_ok d n (s : Depth.side) none =
  let ps = ordered n s in
  let rec go = function p :: (q :: _ as r) -> Depth.next d s p = q && go r | [ p ] -> Depth.next d s p = none | [] -> true in
  go ps && Depth.next d s none = none
  && (ps = [] || List.for_all (fun k -> Depth.next d s (List.hd ps - (k * dir s)) = List.hd ps) [ 1; 100 ])

let side_ok d n (s : Depth.side) none =
  let ps = ordered n s in
  Hashtbl.fold (fun p () ok -> ok && Depth.size d s p = nsize n s p) n.seen true
  && Depth.count d s = List.length ps && next_ok d n s none
  && List.for_all (fun k -> Depth.level d s k = price_at ps k none) [ 0; 1; 2; 3; 5; 8; List.length ps; List.length ps + 1 ]
  && List.for_all (fun k -> Depth.cum d s k = sum n s (take k ps)) [ -1; 0; 1; 2; 3; 5; 10; 1000 ]

let imbalance_ok d n =
  List.for_all
    (fun k ->
      let b = sum n Bid (take k (ordered n Bid)) and a = sum n Ask (take k (ordered n Ask)) in
      float_ok (Depth.imbalance d ~levels:k) (if a + b = 0 then 0. else float_of_int (b - a) /. float_of_int (b + a)))
    [ 1; 2; 5; 20 ]

let microprice_ok d n =
  match (ordered n Bid, ordered n Ask) with
  | b :: _, a :: _ ->
      let bs = float_of_int (M.find b n.bids) and as_ = float_of_int (M.find a n.asks) in
      float_ok (Depth.microprice d) (((float_of_int b *. as_) +. (float_of_int a *. bs)) /. (bs +. as_))
  | _ -> Float.is_nan (Float_u.to_float (Depth.microprice d))

(* The exact range a reader at [since] should get. *)
let expected n since =
  let after = List.filter (fun (v, _) -> v > since) n.history in
  if n.version - since > 64 || List.exists (fun (_, e) -> e = None) after then (min_int, max_int)
  else
    List.fold_left (fun (lo, hi) (_, e) -> let p = Option.get e in (Int.min lo p, Int.max hi p)) (max_int, min_int) after

(* Readers at several versions, each seeing its own range. *)
let changes_ok d n mark =
  let v = n.version in
  List.for_all
    (fun since -> since < n.floor || (Depth.changed_lo d ~since, Depth.changed_hi d ~since) = expected n since)
    [ mark; v; v - 1; v - 63; v - 64; v - 65; 0 ]
  && Depth.version d = v && Depth.dropped d = n.dropped

let agree d n mark =
  best_ok d n && side_ok d n Bid min_int && side_ok d n Ask max_int && imbalance_ok d n && microprice_ok d n
  && changes_ok d n mark

type op = Set of Depth.side * int * int | Clear | Mark | Jump of int

let show = function
  | Set (s, p, q) -> Printf.sprintf "set %s %d %d" (match s with Bid -> "bid" | Ask -> "ask") p q
  | Clear -> "clear"
  | Mark -> "mark"
  | Jump k -> Printf.sprintf "jump %d" k

(* Prices relative to a centre that random-walks and sometimes jumps far;
   a few sets land far from it, so with a small span some are dropped and
   some evict; a third of the sets remove a level. *)
let gen_op =
  QCheck.Gen.(
    oneof_weighted
      [ (40, map3 (fun s off q -> Set ((if s then Bid else Ask), off, q)) bool
              (oneof_weighted [ (20, int_range (-40) 40); (1, int_range (-6000) 6000) ])
              (oneof_weighted [ (1, return 0); (2, int_range 1 50) ]));
        (1, return Clear);
        (4, return Mark);
        (2, map (fun k -> Jump k) (oneof [ int_range (-30) 30; int_range (-20_000) 20_000 ])) ])

let apply d n centre mark = function
  | Set (s, off, q) ->
      Depth.set d ~side:s ~price:(!centre + off) ~size:q;
      nset n s (!centre + off) q
  | Clear -> Depth.clear d; nclear n
  | Mark -> mark := Depth.version d
  | Jump k -> centre := !centre + k

let depth_matches =
  QCheck.Test.make ~count:450 ~name:"depth: random updates match a naive map book"
    QCheck.(pair (make ~print:string_of_int Gen.(oneof_list [ 4096; 1 lsl 16; max_int ]))
              (make ~print:(fun l -> String.concat "; " (List.map show l)) Gen.(list_size (int_range 1 400) gen_op)))
    (fun (cap, ops) ->
      let d = if cap = max_int then Depth.create_sparse () else Depth.create ~max_span:cap () in
      let n = fresh cap and centre = ref 100_000 and mark = ref 0 in
      List.for_all
        (fun op -> apply d n centre mark op; agree d n !mark || QCheck.Test.fail_reportf "after %s" (show op))
        ops)

(* Apply a set to both books. *)
let both d n (s : Depth.side) p q =
  Depth.set d ~side:s ~price:p ~size:q;
  nset n s p q

(* Remove every level more than ten ticks from [mid]. *)
let drop_far d n mid =
  let far (s : Depth.side) p = match s with Bid -> p >= mid || p < mid - 10 | Ask -> p <= mid || p > mid + 10 in
  List.iter (fun s -> List.iter (fun p -> if far s p then both d n s p 0) (ordered n s)) [ Depth.Bid; Ask ]

(* One step of the walk: move the mid, drop what it left behind, add a
   level near it. *)
let walk_step r d n mid =
  let mid = mid + Random.State.int r 7 - 2 and off = 1 + Random.State.int r 10 in
  Hashtbl.reset n.seen;  (* probe only this step's prices: the walk is long *)
  n.history <- [];
  n.floor <- n.version;
  drop_far d n mid;
  if Random.State.bool r then both d n Bid (mid - off) (1 + Random.State.int r 9)
  else both d n Ask (mid + off) (1 + Random.State.int r 9);
  mid

(* A book walking a long way, the feed removing levels behind it: the
   ring follows the price at its minimum size. 20k steps drift ~20k
   ticks, twenty times the ring. *)
let depth_walk =
  QCheck.Test.make ~count:20 ~name:"depth: a long walk keeps the ring small" QCheck.(int_range 1 1000)
    (fun seed ->
      let r = Random.State.make [| seed |] and d = Depth.create () and n = fresh (1 lsl 16) in
      let mid = ref 0 and ok = ref true in
      for _ = 1 to 20_000 do
        mid := walk_step r d n !mid;
        ok := !ok && agree d n n.version && Depth.footprint d <= 8 * (2 * 1024)
      done;
      !ok && !mid > 5_000)

(* The span rule at its edge: [cap - 1] ticks behind the best is kept,
   [cap] is not, on insert and on eviction. *)
let depth_edge =
  QCheck.Test.make ~count:1 ~name:"depth: the span limit is exact" QCheck.unit (fun () ->
      let d = Depth.create ~max_span:4096 () in
      List.iter (fun (p, q) -> Depth.set d ~side:Bid ~price:p ~size:q) [ (10_000, 1); (5_906, 5); (5_905, 2); (5_904, 3) ];
      let inserted = Depth.size d Bid 5_905 = 2 && Depth.size d Bid 5_904 = 0 in
      Depth.set d ~side:Bid ~price:10_001 ~size:4;
      inserted && Depth.size d Bid 5_906 = 5 && Depth.size d Bid 5_905 = 0 && Depth.dropped d = 2 && Depth.count d Bid = 3)

(* A side that never empties while the price drifts 20k ticks: its range
   must be trimmed to the levels in use, or the ring would grow to cover
   the drift. *)
let depth_drift =
  QCheck.Test.make ~count:1 ~name:"depth: a drifting side that never empties stays small" QCheck.unit (fun () ->
      let d = Depth.create () in
      Depth.set d ~side:Bid ~price:0 ~size:1;
      for p = 1 to 20_000 do
        Depth.set d ~side:Bid ~price:p ~size:1;
        Depth.set d ~side:Bid ~price:(p - 1) ~size:0
      done;
      Depth.footprint d <= 8 * 1024 && Depth.count d Bid = 1 && Depth.best_bid d = 20_000 && Depth.size d Bid 20_000 = 1)

(* A crypto-style stub: a book near 6M ticks, then a bid at one tick and
   an ask far above. Both are dropped, memory stays at the cap, and a bid
   that jumps far above evicts the old bids. *)
let depth_far =
  QCheck.Test.make ~count:1 ~name:"depth: far levels are dropped, not stored" QCheck.unit (fun () ->
      let d = Depth.create ~max_span:4096 () in
      for k = 1 to 50 do Depth.set d ~side:Bid ~price:(6_000_000 - k) ~size:k; Depth.set d ~side:Ask ~price:(6_000_000 + k) ~size:k done;
      Depth.set d ~side:Bid ~price:1 ~size:5;
      Depth.set d ~side:Ask ~price:12_000_000 ~size:5;
      let v = Depth.version d in
      let kept = Depth.dropped d = 2 && Depth.size d Bid 1 = 0 && Depth.footprint d <= 8 * 2 * 4096 in
      Depth.set d ~side:Bid ~price:6_010_000 ~size:1;
      kept && Depth.dropped d = 52 && Depth.count d Bid = 1 && Depth.best_bid d = 6_010_000
      && Depth.changed_lo d ~since:v = min_int)

let raises f = match f () with () -> false | exception Invalid_argument _ -> true

let depth_rejects =
  QCheck.Test.make ~count:1 ~name:"depth: bad sizes, prices and spans are rejected" QCheck.unit (fun () ->
      let d = Depth.create () in
      raises (fun () -> Depth.set d ~side:Bid ~price:5 ~size:(-1))
      && raises (fun () -> Depth.set d ~side:Bid ~price:max_int ~size:1)
      && raises (fun () -> Depth.set d ~side:Ask ~price:(-max_int) ~size:1)
      && raises (fun () -> ignore (Depth.create ~max_span:0 ()))
      && Depth.version d = 0 && Depth.count d Bid = 0)

(* ---- Trades ---- *)

let tape_of times =
  let t = Trades.create () in
  List.iteri
    (fun i x ->
      let side : Trades.side = match i mod 3 with 0 -> Buy | 1 -> Sell | _ -> Unknown in
      Trades.append t ~time:x ~price:(100. +. float_of_int i) ~size:(float_of_int (i + 1)) ~side)
    times;
  t

(* Non-decreasing times with repeats. *)
let gen_times =
  QCheck.Gen.(map (fun steps -> List.rev (snd (List.fold_left (fun (x, acc) s -> let x = x +. float_of_int s in (x, x :: acc)) (0., []) steps)))
                (list_size (int_range 0 300) (oneof_weighted [ (1, return 0); (3, int_range 1 5) ])))

let lower_bound_matches =
  QCheck.Test.make ~count:300 ~name:"trades: lower_bound matches a linear scan"
    QCheck.(pair (make gen_times) (float_range (-5.) 1600.))
    (fun (times, q) ->
      let t = tape_of times in
      let probes = q :: List.concat_map (fun x -> [ x; x -. 0.5; x +. 0.5 ]) times in
      List.for_all
        (fun q ->
          let want =
            let rec go i = if i < Trades.length t && Trades.time t i < q then go (i + 1) else i in
            go 0
          in
          Trades.lower_bound t (Float_u.of_float q) = want)
        probes)

let contents t =
  List.init (Trades.length t) (fun i -> (Trades.time t i, Trades.price t i, Trades.size t i, Trades.side t i))

let same a b =
  List.length a = List.length b
  && List.for_all2
       (fun (t, p, s, (d : Trades.side)) (t', p', s', (d' : Trades.side)) ->
         Float.equal t t' && Float.equal p p' && Float.equal s s'
         && match (d, d') with Buy, Buy | Sell, Sell | Unknown, Unknown -> true | _ -> false)
       a b

let prepend_matches =
  QCheck.Test.make ~count:200 ~name:"trades: prepend puts history in front"
    QCheck.(pair (make gen_times) (make gen_times))
    (fun (older, newer) ->
      (* shift [newer] to start where [older] ends: equal times are allowed *)
      let last = List.fold_left (fun _ x -> x) 0. older in
      let newer = List.map (fun x -> x +. last) newer in
      let o = tape_of older and t = tape_of newer in
      let want = contents o @ contents t and v = Trades.version t in
      assert (Trades.origin t = 0);
      Trades.prepend t o;
      assert (Trades.origin t = - List.length older);
      same (contents t) want
      && (Trades.length o = 0 || Trades.version t > v)
      && Trades.lower_bound t (Float_u.of_float last) <= List.length older)

let tape_rejects =
  QCheck.Test.make ~count:1 ~name:"trades: backwards or NaN times and self-prepend are rejected" QCheck.unit (fun () ->
      let t = tape_of [ 1.; 2. ] and late = tape_of [ 3. ] and empty = Trades.create () in
      let append t time () = Trades.append t ~time ~price:1. ~size:1. ~side:Buy in
      raises (append t 1.5) && raises (append t Float.nan) && raises (append empty Float.nan)
      && raises (fun () -> Trades.prepend t late)
      && raises (fun () -> Trades.prepend t t)
      && Trades.length t = 2 && Trades.origin t = 0 && Trades.length empty = 0)

(* ---- Instrument ---- *)

let ticks = [ 0.01; 0.05; 0.25; 0.5; 1. /. 32.; 0.1; 0.001; 5.; 1e-8 ]
let lots = [ 1.; 100.; 0.001; 1e-8; 0.5 ]

(* Counts up to 2^40: past every real book, inside a double's exact
   range. *)
let gen_count = QCheck.Gen.(oneof [ int_range (-1000) 1000; int_range (-(1 lsl 40)) (1 lsl 40) ])

let instrument_round_trip =
  QCheck.Test.make ~count:4000 ~name:"instrument: ticks and lots round trip, prices round to nearest"
    QCheck.(quad (make Gen.(oneof_list ticks)) (make Gen.(oneof_list lots)) (make gen_count) (float_range (-0.5) 0.5))
    (fun (tick, lot, n, frac) ->
      let i = Instrument.make ~symbol:"X" ~tick ~lot () in
      let p = Instrument.of_ticks i n in
      Instrument.to_ticks i p = n
      && Instrument.to_lots i (Instrument.of_lots i n) = n
      (* a price off the grid by under half a tick goes to the nearest *)
      && (Float.abs frac > 0.499 || Instrument.to_ticks i (p +. (frac *. tick)) = n))

let instrument_decimals =
  QCheck.Test.make ~count:1 ~name:"instrument: decimals from the tick" QCheck.unit (fun () ->
      let decimals tick = (Instrument.make ~symbol:"X" ~tick ()).decimals in
      List.map decimals [ 1.; 5.; 0.5; 0.25; 0.1; 0.01; 0.05; 1. /. 32.; 0.001; 1e-8 ]
      = [ 0; 0; 1; 2; 1; 2; 2; 5; 3; 8 ]
      && (Instrument.make ~symbol:"ES" ~tick:0.25 ~decimals:4 ()).decimals = 4
      && match Instrument.make ~symbol:"X" ~tick:0. () with _ -> false | exception Invalid_argument _ -> true)

let instrument_rejects =
  QCheck.Test.make ~count:1 ~name:"instrument: NaN, infinite and huge inputs are rejected" QCheck.unit (fun () ->
      let i = Instrument.make ~symbol:"BTC" ~tick:0.01 ~lot:1e-8 () in
      List.for_all
        (fun x -> raises (fun () -> ignore (Instrument.to_ticks i x)) && raises (fun () -> ignore (Instrument.to_lots i x)))
        [ Float.nan; Float.infinity; Float.neg_infinity; 1e300; -1e300 ]
      && raises (fun () -> ignore (Instrument.make ~symbol:"X" ~tick:Float.nan ())))

let check name = QCheck.Test.make ~count:1 ~name QCheck.unit

let depth_limits =
  check "depth: next from outside the tick range includes the boundary" (fun () ->
      let d = Depth.create () and p = max_int lsr 2 in
      Depth.set d ~side:Bid ~price:p ~size:1;
      Depth.set d ~side:Ask ~price:(-p) ~size:1;
      Depth.next d Bid max_int = p && Depth.next d Ask min_int = -p)

let depth_sum =
  check "depth: cum is exact through max_int and rejects overflow" (fun () ->
      let d = Depth.create () in
      Depth.set d ~side:Bid ~price:2 ~size:(max_int - 1);
      Depth.set d ~side:Bid ~price:1 ~size:1;
      let exact = Depth.cum d Bid 2 = max_int in
      Depth.set d ~side:Bid ~price:1 ~size:2;
      exact && raises (fun () -> ignore (Depth.cum d Bid 2)))

let trade_query =
  check "trades: reject a NaN search key" (fun () ->
      let t = tape_of [ 1.; 2. ] in
      raises (fun () -> ignore (Trades.lower_bound t (Float_u.of_float Float.nan))))

let tick_precision =
  check "instrument: small and large fractional ticks keep their decimals" (fun () ->
      let decimals tick = (Instrument.make ~symbol:"X" ~tick ()).decimals in
      decimals 1e-12 = 12 && decimals 1e-9 = 9 && decimals 1_000_000_000.25 = 2)

let () =
  QCheck_base_runner.run_tests_main
    [ depth_limits; depth_sum; trade_query; tick_precision; depth_matches; depth_walk; depth_edge; depth_drift; depth_far;
      depth_rejects; lower_bound_matches; prepend_matches; tape_rejects;
      instrument_round_trip; instrument_decimals; instrument_rejects ]
