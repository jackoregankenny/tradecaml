open Micro
module Trades = Md.Trades

let () =
  let tape = Trades.create () and older = Trades.create () in
  let f = Flow.create (Fixed { start = 0.; step = 1. }) and v = Vwap.create ~anchor:0. in
  let b = Trade_bars.create (Trades 2) and s = Sweeps.create ~gap:0.5 () in
  let c = Sweeps.columns s in
  let sync () =
    Flow.update f tape ~length:2;
    Vwap.update v tape;
    Trade_bars.update b tape;
    Sweeps.update s tape
  in
  Trades.append tape ~time:0.5 ~price:4. ~size:1. ~side:Unknown;
  sync ();
  Trades.append tape ~time:1. ~price:4. ~size:2. ~side:Unknown;
  sync ();
  assert (Sweeps.first_edit s = 0 && Sweeps.length s = 1 && Sweeps.prints s 0 = 2);
  assert (Flow.cvd f 1 = 3. && Trade_bars.closed b 0 && Vwap.price v = 4.);
  Trades.append older ~time:0. ~price:8. ~size:1. ~side:Unknown;
  Trades.prepend tape older;
  sync ();
  assert (Trades.origin tape = -1 && Flow.cvd f 1 = -2. && Vwap.price v = 5.);
  assert (Trade_bars.length b = 2 && Trade_bars.open_ b 0 = 8.);
  assert (Sweeps.time s 0 = 0. && Sweeps.size s 0 = 4. && Sweeps.prints s 0 = 3);
  assert (Sweeps.first_price s 0 = 8. && Sweeps.last_price s 0 = 4. && Sweeps.vwap s 0 = 5.);
  assert (Colstore.Column.get c.vwap 0 = 5.);
  for i = 1 to 4100 do
    Trades.append tape ~time:1. ~price:1. ~size:0. ~side:(if i mod 2 = 0 then Buy else Sell)
  done;
  Sweeps.update s tape;
  assert (Sweeps.first_edit s = 1 && Sweeps.length s = 4101 && Float.is_nan (Sweeps.vwap s 4100));
  assert (match Sweeps.side s 4100 with Buy -> true | _ -> false);
  Sweeps.update s tape;
  assert (Sweeps.first_edit s = max_int);
  assert (match Sweeps.size s min_int with exception Invalid_argument _ -> true | _ -> false);
  assert (match Sweeps.prints s max_int with exception Invalid_argument _ -> true | _ -> false)
