open Market
open Simulator
open Blind

let decide =
  let open Pure in
  fun state v ->
    let x = (!state * 1664525 + 1013904223 + v.event + v.time + v.position * 37
             + v.cash * 17 + v.bid + v.ask + v.seen.bid + v.seen.ask) land max_int in
    state := x;
    let p = (x lsr 8) mod 11 - 5 in
    match x mod 16 with
    | 0 | 1 | 2 -> #(v.bid, v.ask)
    | 3 | 4 -> #(no_bid, no_ask)
    | 5 -> #(no_bid, v.ask)
    | 6 -> #(v.bid, no_ask)
    | 7 -> #(v.seen.bid, v.seen.ask)
    | 8 | 9 -> #(6, no_ask)
    | 10 | 11 -> #(no_bid, -6)
    | _ -> #(p, p + 1)

exception Difference of view * view

let strategy (seed : int) (expected : view list) =
  let open Pure in
  Blind.strategy ~start:(fun () -> ref seed, ref expected, ref []) (fun (state, rest, history) p ->
      let open Past in
      let v = { event = event p; time = time p; seen = seen p; position = position p;
                cash = cash p; bid = bid p; ask = ask p } in
      (match !rest with
       | [] -> failwith "extra step"
       | want :: tail ->
           if v <> want then raise (Difference (want, v));
           rest := tail);
      history := v :: !history;
      decide state v)

let entries log =
  List.init (Log.length log) (fun i ->
      Log.event log i, Log.side log i, Log.price log i, Log.taken log i)

let show v =
  Printf.sprintf "event %d time %d position %d cash %d bid %d ask %d"
    v.event v.time v.position v.cash v.bid v.ask

let summary (r : Result.t) =
  Printf.sprintf "bought %d sold %d taken %d refused %d sent %d cash %d mark %d"
    r.bought r.sold r.taken r.refused r.sent r.cash r.mark

let check seed events delay post_only =
  let r, data = replay events in
  let day = finish r and log = Log.create () in
  let want, trades, views =
    Simulator.run events data ~first:0 ~stop:(Array.length events) ~delay ~post_only (decide (ref seed))
  in
  let fail a b =
    Printf.ksprintf failwith "seed %d delay %d post_only %b: expected %s, got %s"
      seed delay post_only a b
  in
  match run ~log day ~delay ~post_only (strategy seed views) with
  | exception Difference (a, b) -> fail (show a) (show b)
  | got ->
      if got <> want then fail (summary want) (summary got);
      let pos = want.bought - want.sold in
      assert (Result.position got = pos && Result.worth got = want.cash + pos * want.mark);
      let describe trades =
        String.concat " " (List.map (fun (e, side, p, taken) ->
            Printf.sprintf "%d/%s/%d/%b" e (if side = Hindsight.Buy then "B" else "S") p taken) trades)
      in
      if entries log <> trades then fail (describe trades) (describe (entries log))

(* The sale arrives at 3 and the purchase at 4, both after event 1. *)
let arrival_order () =
  let r, _ = replay [| 0, Add (Buy, 5, 1); 1, Add (Sell, 6, 1) |] in
  let s =
    let open Pure in
    Blind.strategy ~start:(fun () -> ()) (fun () p ->
        if Past.event p = 0 then #(no_bid, 5) else #(6, no_ask))
  in
  let log = Log.create () in
  let _ = run ~log (finish r) ~delay:3 ~post_only:false s in
  assert (entries log = [1, Hindsight.Sell, 5, true; 1, Hindsight.Buy, 6, true])

let () =
  Boundaries.check ();
  arrival_order ();
  for seed = 1 to 500 do
    let events = generate seed in
    List.iter (fun delay ->
        check seed events delay true;
        check seed events delay false) [0; 1; seed mod 9; max_int]
  done
