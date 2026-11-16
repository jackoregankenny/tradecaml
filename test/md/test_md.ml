(* The md library against naive models: Depth against two int maps, the
   tape's lower_bound against a linear scan, prepend against list
   concatenation, Instrument against round trips. *)
open Md
module Float_u = Colstore.Float_u
module M = Map.Make (Int)

(* ---- Depth ---- *)

(* [seen]: every price ever set, probed after each step so a size left
   behind (by a clear or a regrow) shows up. *)
type naive = { mutable bids : int M.t; mutable asks : int M.t; mutable changed : int list; seen : (int, unit) Hashtbl.t }

let fresh () = { bids = M.empty; asks = M.empty; changed = []; seen = Hashtbl.create 64 }
let side_map n (s : Depth.side) = match s with Bid -> n.bids | Ask -> n.asks

let nset n (s : Depth.side) p q =
  let m = side_map n s in
  let old = Option.value ~default:0 (M.find_opt p m) in
  if old <> q then n.changed <- p :: n.changed;
  Hashtbl.replace n.seen p ();
  let m = if q = 0 then M.remove p m else M.add p q m in
  match s with Bid -> n.bids <- m | Ask -> n.asks <- m

let nclear n =
  n.changed <- List.map fst (M.bindings n.bids) @ List.map fst (M.bindings n.asks) @ n.changed;
  n.bids <- M.empty;
  n.asks <- M.empty

(* Prices best first. *)
let ordered n (s : Depth.side) =
  let ps = List.map fst (M.bindings (side_map n s)) in
  match s with Bid -> List.rev ps | Ask -> ps

let rec take k = function [] -> [] | x :: r -> if k <= 0 then [] else x :: take (k - 1) r
let sum n s ps = List.fold_left (fun a p -> a + M.find p (side_map n s)) 0 ps
let feq a b = (Float.is_nan a && Float.is_nan b) || Float.abs (a -. b) <= 1e-9 *. Float.max 1. (Float.abs a)

let agree d n =
  let bids = ordered n Bid and asks = ordered n Ask in
  let best_ok =
    Depth.best_bid d = (match bids with p :: _ -> p | [] -> min_int)
    && Depth.best_ask d = match asks with p :: _ -> p | [] -> max_int
  in
  let side_ok (s : Depth.side) ps none =
    Depth.levels d s = List.length ps
    && Hashtbl.fold (fun p () ok -> ok && Depth.size d s p = Option.value ~default:0 (M.find_opt p (side_map n s))) n.seen true
    && List.for_all
         (fun k -> Depth.level d s k = (match List.nth_opt ps k with Some p -> p | None -> none))
         [ 0; 1; 2; 3; 5; 8; List.length ps; List.length ps + 1 ]
    && List.for_all (fun k -> Depth.cum d s k = sum n s (take k ps)) [ -1; 0; 1; 2; 3; 5; 10; 1000 ]
  in
  let imb_ok =
    List.for_all
      (fun k ->
        let b = sum n Bid (take k bids) and a = sum n Ask (take k asks) in
        let want = if a + b = 0 then 0. else float_of_int (b - a) /. float_of_int (b + a) in
        feq (Float_u.to_float (Depth.imbalance d ~levels:k)) want)
      [ 1; 2; 5; 20 ]
  in
  let micro_ok =
    let want =
      match (bids, asks) with
      | b :: _, a :: _ ->
          let bs = float_of_int (M.find b n.bids) and as_ = float_of_int (M.find a n.asks) in
          ((float_of_int b *. as_) +. (float_of_int a *. bs)) /. (bs +. as_)
      | _ -> Float.nan
    in
    feq (Float_u.to_float (Depth.microprice d)) want
  in
  let dirty_ok =
    match n.changed with
    | [] -> Depth.dirty_lo d = max_int && Depth.dirty_hi d = min_int
    | ps -> List.for_all (fun p -> Depth.dirty_lo d <= p && p <= Depth.dirty_hi d) ps
  in
  best_ok && side_ok Bid bids min_int && side_ok Ask asks max_int && imb_ok && micro_ok && dirty_ok

type op = Set of Depth.side * int * int | Clear | Clean | Jump of int

let show = function
  | Set (s, p, q) -> Printf.sprintf "set %s %d %d" (match s with Bid -> "bid" | Ask -> "ask") p q
  | Clear -> "clear"
  | Clean -> "clean"
  | Jump k -> Printf.sprintf "jump %d" k

(* Prices relative to a centre that random-walks and sometimes jumps far
   (forcing a regrow); a third of the sets remove a level. *)
let gen_op =
  QCheck.Gen.(
    oneof_weighted
      [ (40, map3 (fun s off q -> Set ((if s then Bid else Ask), off, q)) bool (int_range (-40) 40)
              (oneof_weighted [ (1, return 0); (2, int_range 1 50) ]));
        (1, return Clear);
        (4, return Clean);
        (2, map (fun k -> Jump k) (oneof [ int_range (-30) 30; int_range (-20_000) 20_000 ])) ])

let depth_matches =
  QCheck.Test.make ~count:300 ~name:"depth: random updates match a naive map book"
    QCheck.(pair (int_range 0 1) (make ~print:(fun l -> String.concat "; " (List.map show l))
                                    Gen.(list_size (int_range 1 400) gen_op)))
    (fun (small, ops) ->
      let d = Depth.create ~window:(if small = 0 then 16 else 1024) () and n = fresh () in
      let centre = ref 100_000 in
      List.for_all
        (fun op ->
          (match op with
          | Set (s, off, q) ->
              let p = !centre + off in
              Depth.set d ~side:s ~price:p ~size:q;
              nset n s p q
          | Clear -> Depth.clear d; nclear n
          | Clean -> Depth.clean d; n.changed <- []
          | Jump k -> centre := !centre + k);
          agree d n || QCheck.Test.fail_reportf "after %s" (show op))
        ops)

(* A book walking a long way, the feed removing levels behind it: the
   window follows the price instead of growing to cover the walk. *)
let depth_walk =
  QCheck.Test.make ~count:20 ~name:"depth: a long walk keeps the window small"
    QCheck.(int_range 1 1000)
    (fun seed ->
      let r = Random.State.make [| seed |] in
      let d = Depth.create () and n = fresh () in
      let mid = ref 0 and ok = ref true and worst = ref 0 in
      for _ = 1 to 20_000 do
        mid := !mid + Random.State.int r 7 - 2;
        Hashtbl.reset n.seen;  (* probe only this step's prices: the walk is long *)
        (* keep ten levels a side around the mid, drop everything else *)
        let keep (s : Depth.side) p = match s with Bid -> p < !mid && p >= !mid - 10 | Ask -> p > !mid && p <= !mid + 10 in
        List.iter
          (fun (s : Depth.side) ->
            List.iter (fun p -> if not (keep s p) then (Depth.set d ~side:s ~price:p ~size:0; nset n s p 0)) (ordered n s))
          [ Bid; Ask ];
        let s : Depth.side = if Random.State.bool r then Bid else Ask in
        let p = match s with Bid -> !mid - 1 - Random.State.int r 10 | Ask -> !mid + 1 + Random.State.int r 10 in
        let q = 1 + Random.State.int r 9 in
        Depth.set d ~side:s ~price:p ~size:q;
        nset n s p q;
        n.changed <- [];
        Depth.clean d;
        worst := Int.max !worst (Depth.footprint d);
        if not (agree d n) then ok := false
      done;
      (* 20k steps drift ~20k ticks; the window stays at its minimum. *)
      !ok && !mid > 5_000 && !worst <= 8 * (2 * 1024 + 16))

let depth_negative =
  QCheck.Test.make ~count:1 ~name:"depth: negative size is rejected" QCheck.unit (fun () ->
      let d = Depth.create () in
      match Depth.set d ~side:Bid ~price:5 ~size:(-1) with
      | () -> false
      | exception Invalid_argument _ -> true)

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
      let want = contents o @ contents t and v = Trades.version t and org = Trades.origin t in
      Trades.prepend t o;
      same (contents t) want
      && (Trades.length o = 0 || (Trades.version t > v && Trades.origin t = org - Trades.length o))
      && Trades.lower_bound t (Float_u.of_float last) <= List.length older)

let tape_rejects =
  QCheck.Test.make ~count:1 ~name:"trades: time going backwards is rejected" QCheck.unit (fun () ->
      let t = tape_of [ 1.; 2. ] in
      let late = tape_of [ 3. ] in
      (match Trades.append t ~time:1.5 ~price:1. ~size:1. ~side:Buy with
       | () -> false
       | exception Invalid_argument _ -> true)
      && match Trades.prepend t late with () -> false | exception Invalid_argument _ -> true)

(* ---- Instrument ---- *)

let ticks = [ 0.01; 0.05; 0.25; 0.5; 1. /. 32.; 0.1; 0.001; 5.; 1e-8 ]

let instrument_round_trip =
  QCheck.Test.make ~count:2000 ~name:"instrument: ticks round trip, prices round to nearest"
    QCheck.(triple (int_range 0 (List.length ticks - 1)) (int_range (-1_000_000) 1_000_000) (float_range (-0.5) 0.5))
    (fun (k, n, frac) ->
      let tick = List.nth ticks k in
      let i = Instrument.make ~symbol:"X" ~tick ~lot:tick () in
      let p = Instrument.of_ticks i n in
      Instrument.to_ticks i p = n
      && Instrument.to_lots i (Instrument.of_lots i n) = n
      (* a price off the grid by under half a tick goes to the nearest *)
      && (Float.abs frac > 0.499 || Instrument.to_ticks i (p +. (frac *. tick)) = n))

let instrument_decimals =
  QCheck.Test.make ~count:1 ~name:"instrument: decimals from the tick" QCheck.unit (fun () ->
      List.map Instrument.decimals_of [ 1.; 5.; 0.5; 0.25; 0.1; 0.01; 0.05; 1. /. 32.; 0.001; 1e-8 ]
      = [ 0; 0; 1; 2; 1; 2; 2; 5; 3; 8 ]
      && (Instrument.make ~symbol:"ES" ~tick:0.25 ()).decimals = 2
      && (Instrument.make ~symbol:"ES" ~tick:0.25 ~decimals:4 ()).decimals = 4
      && match Instrument.make ~symbol:"X" ~tick:0. () with _ -> false | exception Invalid_argument _ -> true)

let () =
  QCheck_base_runner.run_tests_main
    [ depth_matches; depth_walk; depth_negative; lower_bound_matches; prepend_matches; tape_rejects;
      instrument_round_trip; instrument_decimals ]
