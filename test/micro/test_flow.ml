(* Independent full scans after each tape change. Sizes and prices in
   these models are small integers so only VWAP needs a tolerance. *)
open Micro
module Trades = Md.Trades
module Column = Colstore.Column

type print = { time : float; price : float; size : float; side : Trades.side }

let append tape p = Trades.append tape ~time:p.time ~price:p.price ~size:p.size ~side:p.side
let sum f ps = List.fold_left (fun total p -> total +. f p) 0. ps
let volume = sum (fun p -> p.size)
let notional = sum (fun p -> p.size *. p.price)

(* Search backwards for the first different price on each unknown. *)
let classify prints =
  let rec tick = function
    | [] | [_] -> true
    | a :: (b :: _ as rest) -> if a.price = b.price then tick rest else a.price > b.price
  in
  let rec loop past = function
    | [] -> []
    | p :: rest ->
      let buy = match p.side with Buy -> true | Sell -> false | Unknown -> tick (p :: past) in
      (p, buy) :: loop (p :: past) rest
  in
  loop [] prints

let check_flow flow prints ~start ~stop ~length ~anchor =
  assert (Flow.length flow = length);
  let signed = classify prints in
  let cvd = ref 0. in
  for i = 0 to length - 1 do
    let row = List.filter (fun (p, _) -> p.time >= start i && p.time < stop i) signed in
    let buys, sells = List.partition snd row in
    let buy = volume (List.map fst buys) and sell = volume (List.map fst sells) in
    let inferred = sum (fun (p, _) -> if p.side = Unknown then p.size else 0.) row in
    cvd := !cvd +. sum (fun (p, up) -> if p.time < anchor then 0. else if up then p.size else -.p.size) row;
    assert (Flow.time flow i = start i);
    assert (Flow.buy flow i = buy && Flow.sell flow i = sell);
    assert (Flow.inferred flow i = inferred && Flow.delta flow i = buy -. sell);
    assert (Flow.cvd flow i = !cvd)
  done

let check_vwap v prints anchor =
  let ps = List.filter (fun p -> p.time >= anchor) prints in
  let w = volume ps in
  assert (Vwap.volume v = w);
  if w = 0. then assert (Float.is_nan (Vwap.price v) && Float.is_nan (Vwap.stdev v))
  else begin
    let mean = notional ps /. w in
    let var = sum (fun p -> let d = p.price -. mean in p.size *. d *. d) ps /. w in
    assert (Float.abs (Vwap.price v -. mean) < 1e-10);
    assert (Float.abs (Vwap.stdev v -. Float.sqrt var) < 1e-10)
  end

let check_bars bars threshold prints =
  let reached ps = match threshold with
    | Trade_bars.Trades n -> List.length ps >= n
    | Volume v -> volume ps >= v
    | Notional d -> notional ps >= d
  in
  let rec take group = function
    | p :: rest when not (reached group) -> take (p :: group) rest
    | rest -> List.rev group, rest
  in
  let rec check i = function
    | [] -> assert (Trade_bars.length bars = i)
    | first :: _ as ps ->
      let row, rest = take [] ps in
      let prices = List.map (fun p -> p.price) row in
      assert (Trade_bars.time bars i = first.time);
      assert (Trade_bars.open_ bars i = first.price);
      assert (Trade_bars.close bars i = List.hd (List.rev prices));
      assert (Trade_bars.low bars i = List.fold_left Float.min first.price prices);
      assert (Trade_bars.high bars i = List.fold_left Float.max first.price prices);
      assert (Trade_bars.volume bars i = volume row && Trade_bars.notional bars i = notional row);
      assert (Trade_bars.count bars i = List.length row && Trade_bars.closed bars i = reached row);
      check (i + 1) rest
  in
  check 0 prints

let random_tape seed =
  let rng = Random.State.make [| seed |] in
  let rand = Random.State.int rng in
  let print time =
    let side = match rand 4 with 0 -> Trades.Buy | 1 -> Sell | _ -> Unknown in
    { time; price = 100. +. float_of_int (rand 5); size = float_of_int (rand 6); side }
  in
  let tape = Trades.create () and prints = ref [] in
  let first = ref 0. and last = ref 0. in
  let step () = if rand 2 = 0 then 0. else float_of_int (rand 10) in
  let anchor = float_of_int (rand 50 - 10) and length = ref 0 in
  let starts = Column.create () and next = ref (-12.) in
  Column.reserve starts 100;
  for i = 0 to 99 do
    Column.set starts i !next;
    next := !next +. float_of_int (1 + rand 6)
  done;
  let fixed = Flow.create ~anchor (Fixed { start = -12.; step = 3. }) in
  let irregular = Flow.create ~anchor (Starts starts) in
  let fixed_start i = -12. +. 3. *. float_of_int i and start = Column.get starts in
  let since = ref anchor and vwap = Vwap.create ~anchor in
  let bars = List.map (fun kind -> kind, Trade_bars.create kind)
      [Trade_bars.Trades (1 + rand 10); Volume (1. +. float_of_int (rand 30)); Notional (1. +. float_of_int (rand 2000))] in
  for frame = 0 to 50 do
    let prepend = frame > 0 && rand 7 = 0 in
    if prepend then begin
      let older = Trades.create () and history = ref [] in
      for _ = 1 to 1 + rand 4 do
        first := !first -. step ();
        history := print !first :: !history
      done;
      List.iter (append older) !history;
      Trades.prepend tape older;
      prints := !history @ !prints
    end;
    if frame > 0 then begin
      for _ = 1 to rand 7 do
        last := !last +. step ();
        let p = print !last in
        append tape p;
        prints := !prints @ [p]
      done;
      length := if rand 12 = 0 then rand 70 else Int.min 100 (!length + rand 5)
    end;
    let sync = if prepend then Flow.rebuild else Flow.update in
    sync fixed tape ~length:!length;
    sync irregular tape ~length:!length;
    check_flow fixed !prints ~start:fixed_start ~stop:(fun i -> fixed_start (i + 1)) ~length:!length ~anchor;
    let stop i = if i + 1 = !length then infinity else start (i + 1) in
    check_flow irregular !prints ~start ~stop ~length:!length ~anchor;
    if rand 5 = 0 then begin
      since := float_of_int (rand 300 - 50);
      Vwap.rebuild vwap tape ~anchor:!since
    end else if prepend then Vwap.rebuild vwap tape else Vwap.update vwap tape;
    check_vwap vwap !prints !since;
    List.iter (fun (kind, b) ->
      (if prepend then Trade_bars.rebuild else Trade_bars.update) b tape;
      check_bars b kind !prints) bars
  done

(* Two exact prices 100000 +/- 1/128, weights 1 and 3. Each pair has
   mean 100000 + 1/256 and variance 3/65536, both exact in binary. *)
let precision () =
  let tape = Trades.create () and vwap = Vwap.create ~anchor:0. in
  let squares = ref 0. and total = ref 0. in
  for batch = 1 to 200 do
    for i = 1 to 100_000 do
      let price = 100_000. +. (if i mod 2 = 0 then 1. /. 128. else -1. /. 128.) in
      let size = if i mod 2 = 0 then 3. else 1. in
      Trades.append tape ~time:(float_of_int batch) ~price ~size ~side:Unknown;
      total := !total +. price *. size;
      squares := !squares +. price *. price *. size
    done;
    Vwap.update vwap tape
  done;
  let weight = 40_000_000. and variance = 3. /. 65536. in
  let naive = !squares /. weight -. (!total /. weight *. (!total /. weight)) in
  assert (Vwap.volume vwap = weight && Vwap.price vwap = 100_000. +. 1. /. 256.);
  assert (Float.abs (Vwap.stdev vwap -. Float.sqrt variance) < 1e-12);
  assert (Float.abs (naive -. variance) > variance *. 0.1);
  Printf.printf "20M trades: variance exact %.12g, VWAP %.12g, naive %.12g\n%!"
    variance (Vwap.stdev vwap *. Vwap.stdev vwap) naive

let invalid f = match f () with exception Invalid_argument _ -> () | _ -> assert false

let edges () =
  let tape = Trades.create () and v = Vwap.create ~anchor:0. in
  let f = Flow.create (Fixed { start = 0.; step = 1. }) and b = Trade_bars.create (Volume 1.) in
  let sync () = Flow.update f tape ~length:3; Vwap.update v tape; Trade_bars.update b tape in
  sync ();
  Trades.append tape ~time:0. ~price:2. ~size:1. ~side:Unknown;
  sync ();
  assert (Flow.buy f 0 = 1. && Flow.cvd f 2 = 1. && Trade_bars.closed b 0);
  let older = Trades.create () in
  Trades.append older ~time:0. ~price:3. ~size:0. ~side:Buy;
  Trades.prepend tape older;
  Flow.rebuild f tape ~length:3; Vwap.rebuild v tape; Trade_bars.rebuild b tape;
  assert (Flow.sell f 0 = 1. && Flow.cvd f 2 = -1. && Vwap.price v = 2.);
  assert (Trade_bars.count b 0 = 2 && Trade_bars.open_ b 0 = 3.);
  Trades.append tape ~time:0. ~price:2. ~size:1e30 ~side:Buy;
  sync ();
  assert (Trade_bars.length b = 2 && Trade_bars.time b 1 = 0. && Trade_bars.closed b 1);
  assert (Trade_bars.volume b 1 = 1e30 && Flow.cvd f 2 = 1e30);
  List.iter (fun i ->
    invalid (fun () -> Flow.time f i);
    invalid (fun () -> Trade_bars.count b i)) [min_int; -1; max_int];
  invalid (fun () -> Flow.update f tape ~length:min_int);
  invalid (fun () -> Trade_bars.create (Trades min_int));
  assert (Trade_bars.length (Trade_bars.create (Trades max_int)) = 0);
  List.iter (fun x ->
    invalid (fun () -> Trade_bars.create (Volume x));
    invalid (fun () -> Trade_bars.create (Notional x));
    invalid (fun () -> Flow.create (Fixed { start = 0.; step = x }))) [0.; -1.; nan; infinity; neg_infinity];
  let starts = Column.create () in
  Column.reserve starts 2;
  Column.set starts 0 0.;
  let bounded = Flow.create (Starts starts) in
  Flow.update bounded tape ~length:1;
  List.iter (fun x ->
    Column.set starts 1 x;
    invalid (fun () -> Flow.update bounded tape ~length:2);
    assert (Flow.length bounded = 1 && Flow.cvd bounded 0 = 1e30)) [0.; -1.; nan; infinity];
  List.iter (fun x ->
    invalid (fun () -> Vwap.rebuild ~anchor:x v tape);
    invalid (fun () -> Flow.create ~anchor:x (Starts starts))) [nan; infinity; neg_infinity];
  let bad = Trades.create () in
  Trades.append bad ~time:0. ~price:7. ~size:1. ~side:Sell;
  Trades.append bad ~time:1. ~price:7. ~size:nan ~side:Sell;
  invalid (fun () -> Flow.rebuild f bad ~length:2);
  invalid (fun () -> Trade_bars.rebuild b bad);
  invalid (fun () -> Vwap.rebuild v bad);
  assert (Flow.length f = 3 && Flow.cvd f 2 = 1e30);
  assert (Trade_bars.length b = 2 && Trade_bars.volume b 1 = 1e30);
  assert (Vwap.price v = 2. && Vwap.volume v = 1e30);
  (* A spread below zero: fine by volume, meaningless by notional. *)
  let spread = Trades.create () and by_volume = Trade_bars.create (Volume 2.) in
  Trades.append spread ~time:0. ~price:(-2.) ~size:1. ~side:Sell;
  Trades.append spread ~time:1. ~price:(-1.) ~size:1. ~side:Buy;
  Trade_bars.update by_volume spread;
  assert (Trade_bars.low by_volume 0 = -2. && Trade_bars.closed by_volume 0);
  invalid (fun () -> Trade_bars.update (Trade_bars.create (Notional 1.)) spread)

let growth () =
  let tape = Trades.create () and b = Trade_bars.create (Trades 1) in
  let f = Flow.create (Fixed { start = 0.; step = 1. }) in
  for i = 0 to 4096 do
    Trades.append tape ~time:(float_of_int i) ~price:1. ~size:1. ~side:Unknown;
    Trade_bars.update b tape;
    Flow.update f tape ~length:(i + 1);
    assert (Trade_bars.count b i = 1 && Trade_bars.time b i = float_of_int i);
    assert (Flow.cvd f i = float_of_int (i + 1) && Flow.inferred f i = 1.)
  done;
  assert (Trade_bars.count b 0 = 1 && Flow.cvd f 0 = 1.)

let () =
  edges ();
  growth ();
  for seed = 0 to 99 do random_tape seed done;
  precision ()
