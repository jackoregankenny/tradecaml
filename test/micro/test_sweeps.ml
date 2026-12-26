module Trades = Md.Trades
module S = Micro.Sweeps
module Column = Colstore.Column

type print = { time : float; price : float; size : float; side : Trades.side }

let append t p = Trades.append t ~time:p.time ~price:p.price ~size:p.size ~side:p.side
let code = function Trades.Buy -> 1. | Sell -> -1. | Unknown -> 0.

(* Partition the whole list from scratch. Prices and sizes are small
   integers so the model's notional and volume sums are exact. *)
let runs gap prints =
  let rec take prev acc = function
    | p :: rest when p.side = prev.side && p.time <= prev.time +. gap -> take p (p :: acc) rest
    | rest -> List.rev acc, rest
  in
  let rec split = function
    | [] -> []
    | p :: rest ->
      let row, rest = take p [p] rest in
      row :: split rest
  in
  split prints

let check tape s gap rows =
  let fresh = S.create ~gap () in
  S.update fresh tape;
  assert (S.length s = List.length rows && S.length fresh = S.length s);
  let c = S.columns s in
  List.iteri (fun i ps ->
    let first = List.hd ps and last = List.hd (List.rev ps) in
    let size = List.fold_left (fun v p -> v +. p.size) 0. ps in
    let value = List.fold_left (fun v p -> v +. p.size *. p.price) 0. ps in
    let field read col expected =
      let x = read s i in
      assert (Float.equal x (read fresh i) && Float.equal x (Column.get col i));
      assert (Float.equal x expected || Float.abs (x -. expected) < 1e-12)
    in
    field S.time c.time first.time;
    field S.first_price c.first_price first.price;
    field S.last_price c.last_price last.price;
    field S.size c.size size;
    field S.vwap c.vwap (value /. size);
    field (fun s i -> code (S.side s i)) c.side (code first.side);
    field (fun s i -> float_of_int (S.prints s i)) c.prints (float_of_int (List.length ps))
  ) rows

let stream seed =
  let rng = Random.State.make [| seed |] in
  let rand n = Random.State.int rng n in
  let gap = match seed mod 5 with
    | 0 -> 0. | 1 -> 0.25 | 2 -> 0.5 | 3 -> Float.max_float
    | _ -> float_of_int (rand 17) /. 8.
  in
  let s = S.create ~gap () and tape = Trades.create () in
  let cols = S.columns s and prints = ref [] and rows = ref [] in
  let batch time direction =
    List.init (rand 12) (fun _ ->
      time := !time +. direction *. float_of_int (rand 5) /. 4.;
      let side = match rand 4 with 0 -> Trades.Buy | 1 -> Sell | _ -> Unknown in
      { time = !time; side; price = float_of_int (rand 201 - 100); size = float_of_int (rand 5) })
  in
  let first = ref 0. and last = ref 0. in
  for _ = 1 to 25 do
    let history = if rand 4 = 0 then List.rev (batch first (-1.)) else [] in
    let older = Trades.create () and tail = batch last 1. in
    List.iter (append older) history;
    Trades.prepend tape older;
    List.iter (append tape) tail;
    prints := history @ !prints @ tail;
    let next = runs gap !prints in
    let rec diff i old now = match old, now with
      | [], [] -> max_int
      | a :: xs, b :: ys when List.length a = List.length b -> diff (i + 1) xs ys
      | _ -> i
    in
    S.update s tape;
    assert (S.columns s == cols);
    assert (S.first_edit s = (if history = [] then diff 0 !rows next else 0));
    check tape s gap next;
    rows := next;
    S.update s tape;
    assert (S.first_edit s = max_int)
  done

let invalid f = match f () with exception Invalid_argument _ -> () | _ -> assert false

let edges () =
  List.iter (fun gap -> invalid (fun () -> S.create ~gap ())) [-1.; nan; infinity; neg_infinity];
  let s = S.create () and tape = Trades.create () in
  S.update s tape;
  assert (S.length s = 0 && S.first_edit s = max_int);
  for i = 0 to 4096 do
    Trades.append tape ~time:(float_of_int i) ~price:1. ~size:0. ~side:Unknown;
    S.update s tape;
    assert (S.first_edit s = i && Float.is_nan (S.vwap s i))
  done;
  Trades.append tape ~time:4096. ~price:2. ~size:3. ~side:Unknown;
  S.update s tape;
  assert (S.first_edit s = 4096 && S.prints s 4096 = 2 && S.vwap s 4096 = 2. && S.time s 0 = 0.);
  List.iter (fun i ->
    invalid (fun () -> S.side s i);
    invalid (fun () -> S.prints s i);
    invalid (fun () -> S.vwap s i)) [min_int; -1; S.length s; max_int]

let rejected ~prepend ~time ~price ~size =
  let s = S.create () and tape = Trades.create () in
  Trades.append tape ~time:0. ~price:4. ~size:1. ~side:Buy;
  S.update s tape;
  let batch = if prepend then Trades.create () else tape in
  Trades.append batch ~time:0. ~price:5. ~size:3. ~side:Buy;
  Trades.append batch ~time ~price ~size ~side:Buy;
  if prepend then Trades.prepend tape batch;
  for _ = 1 to 2 do
    invalid (fun () -> S.update s tape);
    assert (S.length s = 1 && S.size s 0 = 1. && S.vwap s 0 = 4. && S.prints s 0 = 1 && S.first_edit s = 0)
  done

(* Half a million prints at each price. Without centring, every
   adjustment in the second half rounds away at this base. *)
let precision () =
  let s = S.create () and tape = Trades.create () and base = 1e12 in
  for batch = 1 to 1000 do
    let price, size = if batch <= 500 then base, 1. else base +. 0.25, 3. in
    for _ = 1 to 1000 do Trades.append tape ~time:0. ~price ~size ~side:Buy done;
    S.update s tape
  done;
  assert (S.length s = 1 && S.prints s 0 = 1_000_000 && S.size s 0 = 2_000_000.);
  assert (S.vwap s 0 = base +. 0.1875)

let () =
  edges ();
  List.iter (fun prepend ->
    List.iter (fun size -> rejected ~prepend ~time:0. ~price:1. ~size) [-1.; nan; infinity; neg_infinity];
    List.iter (fun price -> rejected ~prepend ~time:0. ~price ~size:1.) [nan; infinity; neg_infinity]
  ) [true; false];
  rejected ~prepend:false ~time:infinity ~price:1. ~size:1.;
  for seed = 0 to 99 do stream seed done;
  precision ()
