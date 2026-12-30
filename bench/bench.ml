(* Native micro-benchmarks for the core engine. Run:
     scripts/bench.sh bench [points] [--line-only] *)
open Tradecaml

let now = Clock.now

(* Minor-heap words allocated per measured call: 0 means the hot path is
   allocation-free. *)
let words = ref 0.

let report ?(calls = 1) name st =
  let s = Frame_stats.summary st in
  Printf.printf "  %-34s p50 %8.4f  p95 %8.4f  p99 %8.4f  max %8.4f ms  alloc %6.1f w/call\n%!"
    name s.p50 s.p95 s.p99 s.max (!words /. float_of_int calls)

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 1_000_000 in
  Printf.printf "tradecaml core benchmark: %d points\n%!" n;
  let t0 = now () in
  let xs, ys = Gen.walk n in
  let t1 = now () in
  let s = Series.of_arrays xs ys in
  let t2 = now () in
  Printf.printf "  generate %.1f ms, build series+pyramid %.1f ms, footprint %.1f MB\n%!"
    (t1 -. t0) (t2 -. t1)
    (float_of_int (Series.footprint s) /. 1048576.);
  let m = Model.create ~series:s () in
  (* 1500 CSS px plot on a 2x display. *)
  (Model.plot m).width <- 3000.;
  (Model.plot m).height <- 1400.;
  Model.fit m;
  let frames = 2000 in
  let run name setup step =
    setup ();
    let st = Frame_stats.create frames in
    words := 0.;
    for i = 0 to frames - 1 do
      step i;
      let w0 = Gc.minor_words () in
      let a = now () in
      Model.update m;
      let b = now () in
      words := !words +. (Gc.minor_words () -. w0);
      Frame_stats.add st (b -. a)
    done;
    report ~calls:frames (Printf.sprintf "%s (%d verts)" name (Lod.length (Model.lod m))) st
  in
  run "update, all data visible" (fun () -> Model.fit m) (fun _ -> ());
  run "update, panning full view" (fun () -> Model.fit m) (fun i ->
      Model.pan_px m (if i mod 400 < 200 then 7. else -7.));
  run "update, 10% view panning"
    (fun () -> Model.fit m; Model.zoom_x_at m ~px:1500. ~factor:0.1)
    (fun i -> Model.pan_px m (if i mod 400 < 200 then 7. else -7.));
  run "update, zoom in/out sweep" (fun () -> Model.fit m) (fun i ->
      Model.zoom_x_at m ~px:1500. ~factor:(if i mod 200 < 100 then 0.95 else 1. /. 0.95));
  run "update, 2k points visible"
    (fun () -> Model.fit m; Model.zoom_x_at m ~px:1500. ~factor:(2000. /. float_of_int n))
    (fun i -> Model.pan_px m (if i mod 400 < 200 then 3. else -3.));
  (* Live updates: append + recompute, following the right edge. *)
  Model.fit m;
  let st = Frame_stats.create frames in
  words := 0.;
  let r = Gen.rng 7l in
  for _ = 1 to frames do
    let x = Series.last_x (Model.series m) +. 60. in
    let y = Gen.tick r ~last:(Series.last_y (Model.series m)) ~vol:0.001 in
    let w0 = Gc.minor_words () in
    let a = now () in
    Model.append m x y;
    Model.set_last m (y *. 1.0001);
    Model.update m;
    Frame_stats.add st (now () -. a);
    words := !words +. (Gc.minor_words () -. w0)
  done;
  report ~calls:frames "append + set_last + update" st;
  if Array.length Sys.argv > 2 && Sys.argv.(2) = "--line-only" then exit 0;
  words := 0.;
  let st = Frame_stats.create 100_000 in
  let rr = Series.range () in
  let len = Series.length s in
  for i = 0 to 99_999 do
    let a = (i * 7919) mod len in
    let b = min len (a + ((i * 104729) mod len)) in
    let t = now () in
    Series.minmax s a b rr;
    Frame_stats.add st (now () -. t)
  done;
  report "minmax, random ranges" st

(* ---- Candles ---- *)

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 1_000_000 in
  Printf.printf "candles: %d bars\n%!" n;
  let t0 = now () in
  let b = Gen.bars n in
  Printf.printf "  generate + build %.1f ms, footprint %.1f MB\n%!" (now () -. t0)
    (float_of_int (Bars.footprint b) /. 1048576.);
  (* As a page hands them over: whole columns, already in memory. *)
  let column get = Float.Array.init n (get b) in
  let time = column Bars.time and open_ = column Bars.open_ and high = column Bars.high in
  let low = column Bars.low and close = column Bars.close and volume = column Bars.volume in
  let a = now () in
  let loaded = Bars.of_arrays ~time ~open_ ~high ~low ~close ~volume in
  Printf.printf "  load whole columns %.1f ms\n%!" (now () -. a);
  assert (Bars.length loaded = n);
  let m = Model.create_data (Model.Bars b) in
  let plot = Model.plot m and vol = Model.volume_plot m in
  plot.width <- 3000.;
  plot.height <- 1120.;
  vol.top <- 1122.;
  vol.width <- 3000.;
  vol.height <- 278.;
  Model.fit m;
  let a = now () in
  Model.update ~min_bar_px:6. ~wick:2. m;
  Printf.printf "  first frame, all bars (builds merged levels) %.2f ms\n%!" (now () -. a);
  let frames = 2000 in
  let run name setup step =
    setup ();
    let st = Frame_stats.create frames in
    words := 0.;
    for i = 0 to frames - 1 do
      step i;
      let w0 = Gc.minor_words () in
      let a = now () in
      Model.update ~min_bar_px:6. ~wick:2. m;
      let b = now () in
      words := !words +. (Gc.minor_words () -. w0);
      Frame_stats.add st (b -. a)
    done;
    let o = Model.candles m in
    report ~calls:frames
      (Printf.sprintf "%s (%d candles x%d)" name (Candles.drawn o) (Candles.group o))
      st
  in
  let pan i = Model.pan_px m (if i mod 400 < 200 then 7. else -7.) in
  run "all bars, panning" (fun () -> Model.fit m) pan;
  run "last 150 bars, panning" (fun () -> Model.show_last m 150) pan;
  run "last 2000 bars, panning" (fun () -> Model.show_last m 2000) pan;
  run "zoom in/out sweep" (fun () -> Model.fit m) (fun i ->
      Model.zoom_x_at m ~px:1500. ~factor:(if i mod 200 < 100 then 0.95 else 1. /. 0.95));
  let r = Gen.rng 9l in
  run "live tick + new bar every 10" (fun () -> Model.show_last m 150) (fun i ->
      let p = Bars.last_close b in
      if i mod 10 = 0 then
        Model.append_bar m ~time:(Bars.last_time b +. 60.) ~open_:p ~high:p ~low:p ~close:p ~volume:0.
      else Model.tick m ~price:(p *. (1. +. ((Gen.next r -. 0.5) *. 0.001))) ~volume:7.);
  run "live tick, all bars in view" (fun () -> Model.fit m) (fun _ ->
      let p = Bars.last_close b in
      Model.tick m ~price:(p *. (1. +. ((Gen.next r -. 0.5) *. 0.001))) ~volume:7.)

(* ---- Indicators ---- *)

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 1_000_000 in
  Printf.printf "indicators: %d bars\n%!" n;
  let b = Gen.bars n in
  let specs =
    Indicator.[ Sma 20; Ema 50; Bollinger (20, 2.); Vwap; Rsi 14; Macd (12, 26, 9) ]
  in
  let inds =
    List.map
      (fun spec ->
        let ind = Indicator.create spec in
        let a = now () in
        Indicator.update ind b;
        Printf.printf "  %-14s full %6.1f ms\n%!" (Indicator.name ind) (now () -. a);
        ind)
      specs
  in
  let frames = 2000 in
  let st = Frame_stats.create frames and r = Gen.rng 5l in
  words := 0.;
  for i = 0 to frames - 1 do
    let p = Bars.last_close b in
    if i mod 10 = 0 then
      Bars.append b ~time:(Bars.last_time b +. 60.) ~open_:p ~high:p ~low:p ~close:p ~volume:0.
    else Bars.tick b ~price:(p *. (1. +. ((Gen.next r -. 0.5) *. 0.001))) ~volume:7.;
    let a = now () in
    List.iter (fun ind -> Indicator.update ind b) inds;
    Frame_stats.add st (now () -. a)
  done;
  report "all six, live tick (new bar /10)" st;
  (* Overlay lines through the line LOD, as the chart draws them. *)
  let m = Model.create_data (Model.Bars b) in
  let plot = Model.plot m in
  plot.width <- 3000.;
  plot.height <- 1120.;
  let lines = List.concat_map (fun ind -> Array.to_list (Indicator.outputs ind)) inds in
  let lods = List.map (fun _ -> Lod.out ()) lines in
  let run name setup step =
    setup ();
    let st = Frame_stats.create frames in
    for i = 0 to frames - 1 do
      step i;
      Model.update ~min_bar_px:6. ~wick:2. m;
      let group = Candles.group (Model.candles m) in
      let a = now () in
      List.iter2 (fun s o -> Lod.compute_grouped s (Model.view m) plot ~group ~origin:(Bars.origin b) o) lines lods;
      Frame_stats.add st (now () -. a)
    done;
    report (Printf.sprintf "%s (%d lines)" name (List.length lines)) st
  in
  let pan i = Model.pan_px m (if i mod 400 < 200 then 7. else -7.) in
  run "lines, all bars, panning" (fun () -> Model.fit m) pan;
  run "lines, last 150 bars, panning" (fun () -> Model.show_last m 150) pan;
  run "lines, zoom sweep" (fun () -> Model.fit m) (fun i ->
      Model.zoom_x_at m ~px:1500. ~factor:(if i mod 200 < 100 then 0.95 else 1. /. 0.95))

(* ---- Tracks: a point per bar on 1M bars, placed then drawn ---- *)

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 1_000_000 in
  let b = Gen.bars n in
  let tr = Track.create ~name:"P&L" ~overlay:false Track.Line in
  for i = 0 to n - 1 do Track.add tr ~time:(Bars.time b i +. 30.) (Bars.close b i) done;
  let a = now () in
  Track.sync tr b ~interval:60.;
  Printf.printf "tracks: %d points\n  place all             %6.1f ms\n%!" n (now () -. a);
  let m = Model.create_data (Model.Bars b) in
  let plot = Model.plot m in
  plot.width <- 3000.;
  plot.height <- 1120.;
  let frames = 2000 in
  let run name setup step =
    setup ();
    let st = Frame_stats.create frames in
    words := 0.;
    for i = 0 to frames - 1 do
      step i;
      let w0 = Gc.minor_words () in
      let a = now () in
      Track.sync tr b ~interval:60.;
      Lod.compute (Track.placed tr) (Model.view m) plot (Track.lod tr);
      let b = now () in
      words := !words +. (Gc.minor_words () -. w0);
      Frame_stats.add st (b -. a)
    done;
    report ~calls:frames name st
  in
  let pan i = Model.pan_px m (if i mod 400 < 200 then 7. else -7.) in
  let w0 = Gc.minor_words () in
  for _ = 1 to 1000 do Track.sync tr b ~interval:60. done;
  Printf.printf "  sync, nothing new     %6.1f w/call\n%!" ((Gc.minor_words () -. w0) /. 1000.);
  run "track, all points, panning" (fun () -> Model.fit m) pan;
  run "track, last 150 bars, panning" (fun () -> Model.show_last m 150) pan;
  run "track, live point per frame" (fun () -> Model.show_last m 150) (fun _ ->
      Track.add tr ~time:(Bars.last_time b +. 59.) (Bars.last_close b))

(* ---- Volume profile ---- *)

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 1_000_000 in
  Printf.printf "volume profile: %d bars\n%!" n;
  let b = Gen.bars n in
  let m = Model.create_data (Model.Bars b) in
  let plot = Model.plot m in
  plot.width <- 3000.;
  plot.height <- 1120.;
  let o = Profile.out () and frames = 2000 in
  let run name setup step =
    setup ();
    Model.update m;
    Profile.compute b (Model.view m) plot ~log:false ~row_px:10. ~width:600. ~line:2. o;
    let st = Frame_stats.create frames in
    words := 0.;
    for i = 0 to frames - 1 do
      step i;
      Model.update m;
      let w0 = Gc.minor_words () in
      let a = now () in
      Profile.compute b (Model.view m) plot ~log:false ~row_px:10. ~width:600. ~line:2. o;
      let d = now () -. a in
      words := !words +. (Gc.minor_words () -. w0);
      Frame_stats.add st d
    done;
    report ~calls:frames (Printf.sprintf "%s (%d rects)" name (Profile.length o)) st
  in
  let pan i = Model.pan_px m (if i mod 400 < 200 then 7. else -7.) in
  run "profile, all bars, panning" (fun () -> Model.fit m) pan;
  run "profile, last 2000 bars, panning" (fun () -> Model.show_last m 2000) pan;
  run "profile, zoom sweep" (fun () -> Model.fit m) (fun i ->
      Model.zoom_x_at m ~px:1500. ~factor:(if i mod 200 < 100 then 0.95 else 1. /. 0.95));
  let r = Gen.rng 9l in
  run "profile, live ticks, last 150" (fun () -> Model.show_last m 150) (fun _ ->
      let p = Bars.last_close b in
      Bars.tick b ~price:(p *. (1. +. ((Gen.next r -. 0.5) *. 0.001))) ~volume:7.);
  let a = now () in
  Model.fit m;
  Model.update m;
  Profile.compute b (Model.view m) plot ~log:false ~row_px:10. ~width:600. ~line:2. (Profile.out ());
  Printf.printf "  first profile, all bars %.1f ms\n%!" (now () -. a)

(* ---- Session profiles ---- *)

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 1_000_000 in
  Printf.printf "session profiles: %d one-minute bars\n%!" n;
  let b = Gen.bars n in
  let m = Model.create_data (Model.Bars b) in
  let plot = Model.plot m in
  plot.width <- 3000.;
  plot.height <- 1120.;
  let frames = 2000 in
  List.iter
    (fun (label, mode) ->
      let o = Sessions.out () in
      let run name setup step =
        setup ();
        let st = Frame_stats.create frames in
        words := 0.;
        for i = 0 to frames - 1 do
          step i;
          Model.update m;
          let w0 = Gc.minor_words () in
          let a = now () in
          Sessions.compute b (Model.view m) plot ~mode ~log:false ~row_px:12. ~min_px:80. ~line:2. o;
          let d = now () -. a in
          words := !words +. (Gc.minor_words () -. w0);
          Frame_stats.add st d
        done;
        report ~calls:frames (Printf.sprintf "%s %s (%d sessions)" label name (Sessions.drawn o)) st
      in
      let pan i = Model.pan_px m (if i mod 400 < 200 then 7. else -7.) in
      run "3 days, panning" (fun () -> Model.show_last m 4320) pan;
      run "zoom sweep" (fun () -> Model.show_last m 4320) (fun i ->
          Model.zoom_x_at m ~px:1500. ~factor:(if i mod 200 < 100 then 0.98 else 1. /. 0.98)))
    [ ("SVP", Sessions.Volume); ("TPO", Sessions.Tpo) ]

(* ---- Trades and order book depth ---- *)

let () =
  let n = Book.cap in
  let b = Gen.bars n and d = Depth.create () in
  let bk = Book.create ~tick:0.01 ~row0:9500 ~rows:1024 b in
  for i = 0 to 99 do
    Depth.set d ~side:Bid ~price:(9999 - i) ~size:(i + 1);
    Depth.set d ~side:Ask ~price:(10001 + i) ~size:(i + 1)
  done;
  let a = now () in
  for i = 0 to n - 1 do Book.record_at bk ~i d done;
  let built = now () -. a in
  let a = now () in
  for k = 1 to 14 do Book.prepare bk k done;
  Printf.printf "order book: %d bars x %d rows, build %.1f ms, 14 merged levels %.1f ms\n%!" n
    (Book.rows bk) built (now () -. a);
  let measure name f =
    let frames = 2000 in
    let st = Frame_stats.create frames in
    words := 0.;
    for i = 0 to frames - 1 do
      let w0 = Gc.minor_words () and a = now () in
      f i;
      let d = now () -. a in
      words := !words +. (Gc.minor_words () -. w0);
      Frame_stats.add st d
    done;
    report ~calls:frames name st
  in
  measure "book, 200 resting prices" (fun i ->
      Depth.set d ~side:Bid ~price:(10000 - (i mod 100)) ~size:(i + 1);
      Book.record bk d);
  let j1 = Book.origin bk + n - 1 in
  measure "same, then colours for 2,000 columns" (fun i ->
      Depth.set d ~side:Bid ~price:(10000 - (i mod 100)) ~size:(3000 + i);
      Book.record bk d;
      ignore (Book.brightest bk ~k:0 ~j0:(j1 - 1999) ~j1 : int));
  let fp = Footprint.create () and tape = Trades.create () in
  let time = Bars.last_time b and price = Bars.last_close b in
  let trade () =
    Trades.append tape ~time ~price ~size:1. ~side:Buy;
    Footprint.record fp b tape
  in
  trade ();
  measure "footprint, 100 live trades" (fun _ -> for _ = 1 to 100 do trade () done)

(* ---- History backfill ---- *)

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 1_000_000 in
  let full = Gen.bars (n + 2000) in
  let b = Feed.slice full 2000 (n + 2000) and older = Feed.slice full 0 2000 in
  let inds = List.map Indicator.create Indicator.[ Sma 20; Ema 50; Rsi 14; Macd (12, 26, 9) ] in
  List.iter (fun i -> Indicator.update i b) inds;
  let o = Candles.out () in
  Candles.warm b o;
  let a = now () in
  Bars.prepend b older;
  let p = now () in
  List.iter (fun i -> Indicator.update i b) inds;
  let q = now () in
  Candles.warm b o;
  Printf.printf "backfill 2000 bars onto %d: prepend %.1f ms, 4 indicators %.1f ms, candle levels %.1f ms\n%!"
    n (p -. a) (q -. p) (now () -. q)

(* ---- Growth ---- *)

let () =
  let n = 10_000_000 in
  let b = Bars.create () and worst = ref 0. and slow = ref 0 in
  let t0 = now () in
  for i = 0 to n - 1 do
    let p = 100. +. float_of_int (i land 255) in
    let a = now () in
    Bars.append b ~time:(float_of_int i) ~open_:p ~high:(p +. 1.) ~low:(p -. 1.) ~close:p ~volume:1.;
    let d = now () -. a in
    if d > !worst then worst := d;
    if d > 1. then incr slow
  done;
  Printf.printf "growth to %d bars: total %.0f ms, worst append %.2f ms, %d over 1 ms\n%!" n
    (now () -. t0) !worst !slow
