(* Keep the mode checks on the callers, across the public interfaces. *)
open Pure

let indicators : (unit -> unit) @ stateless = fun () ->
  let open Colstore in
  let src = Column.create () and dst = Column.create () in
  Column.reserve src 3;
  Column.reserve dst 3;
  for i = 0 to 2 do Column.set src i (float_of_int (1 lsl i)) done;
  Ta.Kernel.sma ~src ~dst ~first:0 ~p:2 ~from:0 ~n:3;
  assert (Float.equal (Column.get dst 2) 3.);
  Stats.Realised.close_to_close ~src ~dst ~first:0 ~p:2 ~periods_per_year:#1. ~from:0 ~n:3;
  assert (Float.equal (Column.get dst 2) 0.);
  let a = Grow.ints 1 in
  a.(0) <- 7;
  assert ((Grow.ints_keep a 2 ~fill:0).(0) = 7)

let order_flow : (unit -> unit) @ stateless = fun () ->
  let open Md in
  let open Micro in
  let orders = Orders.create () in
  Orders.add orders ~id:1 ~side:Bid ~price:100 ~qty:2 ~born:0;
  let book = Orders.depth orders in
  assert (Orders.price orders 1 = Depth.best_bid book);
  assert (Orders.qty orders 1 = Depth.size book Bid 100);
  let tape = Trades.create () in
  Trades.append tape ~time:0. ~price:100. ~side:Buy ~size:2.;
  let flow = Flow.create (Fixed { start = 0.; step = 1. }) and vwap = Vwap.create ~anchor:0. in
  Flow.update flow tape ~length:1;
  Vwap.update vwap tape;
  assert Float.(equal (Flow.delta flow 0) 2. && equal (Vwap.price vwap) 100.);
  let s = Sampler.create ~width:1. () in
  Sampler.add s ~time:0. 100.;
  Sampler.add s ~time:1. 103.;
  let times = Sampler.unsafe_time s and mids = Sampler.unsafe_last s and n = Sampler.length s in
  assert (Asof.find (Asof.create ()) times ~n #1. = 1);
  let m = Markout.create ~horizons:[| 1. |] in
  Markout.add m ~time:0. ~price:100. ~size:2. ~side:Buy;
  Markout.resolve m ~times ~mids ~n;
  assert (Float.equal (Float_u.to_float (Markout.get m ~fill:0 ~horizon:0)) 3.)

let maker () =
  Blind.strategy ~start:(fun () -> Stats.Ewm.create ~half_life:1.) (fun e past ->
    let at = float_of_int (Blind.Past.time past) in
    let price = float_of_int (Blind.Past.seen past) in
    Stats.Ewm.add e ~at:(Float_u.of_float at) (Float_u.of_float price);
    let mid = int_of_float (Float_u.to_float (Stats.Ewm.mean e)) in
    #{ bid = mid - 1; bid_size = 1; ask = mid + 1; ask_size = 1 })

let replay () =
  let h = Hindsight.create () in
  let r = Blind.Recorder.create h in
  let see time signal =
    ignore (Hindsight.begin_event h);
    if time = 0 then begin
      Hindsight.resized h ~side:Buy ~price:95 ~by:1;
      Hindsight.resized h ~side:Sell ~price:110 ~by:1
    end;
    if time = 2 then begin
      Hindsight.rested h ~side:Sell ~price:101 ~lots:1;
      Hindsight.resized h ~side:Sell ~price:101 ~by:1
    end;
    Hindsight.touch h ~bid:95 ~ask:(if time = 2 then 101 else 110);
    Blind.Recorder.see r ~time signal
  in
  see 0 100;
  see 1 103;
  see 2 103;
  (* The second mean is 102. The offer at 101 hits the resting bid. *)
  let day = Blind.finish r and strategy = maker () in
  let run () = Blind.run day ~delay:0 ~post_only:true strategy in
  let result = run () in
  assert (result.bought = 1 && result.sold = 0 && result.cash = -101);
  assert (Stdlib.( = ) (run ()) result)

let worker : (unit -> unit) @ portable = fun () ->
  indicators ();
  order_flow ();
  replay ();
  let b = Lob.create () in
  ignore (Lob.limit b ~id:1 ~side:Buy ~price:100 ~qty:1 ~tif:Day);
  assert (Lob.best_bid b = 100);
  let series = Colstore.Series.create () in
  for i = 0 to 31 do Colstore.Series.append series (float_of_int i) (float_of_int i) done;
  let chart = Engine.Model.create ~series () in
  Engine.Model.update chart;
  let bars = Market.Bars.create () in
  Engine.Candles.warm bars (Engine.Candles.out ());
  assert (Downsample.Lod.length (Downsample.Lod.out ()) = 0);
  assert (String.equal (Scale.Text.fixed 2 1.) "1.00");
  assert (Cal.Civil.days 1970 1 1 = 0);
  ignore (Keys.Fuzzy.create ());
  ignore (Ui.Ladder.create (Md.Depth.create ()));
  ignore (Table.Layout.create [||]);
  assert (Itch.Stock.events (Itch.Stock.create ()) = 0)

(* This standalone test has no pool. Exercise the portable caller on one worker. *)
let () = Domain.join ((Domain.Safe.spawn [@alert "-do_not_spawn_domains"]) worker)
