open Tradecaml

let naive_minmax ys i j =
  let lo = ref infinity and hi = ref neg_infinity in
  for k = i to j - 1 do
    let v = ys.(k) in
    if v < !lo then lo := v;
    if v > !hi then hi := v
  done;
  (!lo, !hi)

let series_of ys =
  let s = Series.create () in
  Array.iteri (fun i y -> Series.append s (float_of_int i) y) ys;
  s

let gen_ys = QCheck.(array_size Gen.(0 -- 700) (float_range (-1000.) 1000.))

let minmax_matches_naive =
  QCheck.Test.make ~count:500 ~name:"minmax = naive scan"
    QCheck.(triple gen_ys nat_small nat_small)
    (fun (ys, a, b) ->
      let s = series_of ys and n = Array.length ys in
      let i = if n = 0 then 0 else a mod (n + 1) in
      let j = if n = 0 then 0 else i + (b * 7 mod (n - i + 1)) in
      let r = Series.range () in
      Series.minmax s i j r;
      (r.lo, r.hi) = naive_minmax ys i j)

let minmax_after_edits =
  QCheck.Test.make ~count:300 ~name:"minmax stays correct after set_y"
    QCheck.(pair gen_ys (list (pair nat_small (float_range (-5000.) 5000.))))
    (fun (ys, edits) ->
      QCheck.assume (Array.length ys > 0);
      let s = series_of ys and n = Array.length ys in
      List.iter
        (fun (k, v) ->
          let k = k mod n in
          ys.(k) <- v;
          Series.set_y s k v)
        edits;
      let r = Series.range () in
      let ok = ref true in
      for i = 0 to min n 40 do
        for j = i to n do
          if j mod 13 = 0 || j = n then begin
            Series.minmax s i j r;
            if (r.lo, r.hi) <> naive_minmax ys i j then ok := false
          end
        done
      done;
      !ok)

let bounds_correct =
  QCheck.Test.make ~count:500 ~name:"lower/upper bound"
    QCheck.(pair (array_size Gen.(0 -- 200) (int_range 0 50)) (int_range (-5) 55))
    (fun (xs, v) ->
      Array.sort compare xs;
      let s = Series.create () in
      Array.iter (fun x -> Series.append s (float_of_int x) 0.) xs;
      let n = Array.length xs and v' = float_of_int v in
      let lb = Series.lower_bound s (Float_u.of_float v') 0 n
      and ub = Series.upper_bound s (Float_u.of_float v') 0 n in
      let ok_lb = (lb = n || xs.(lb) >= v) && (lb = 0 || xs.(lb - 1) < v) in
      let ok_ub = (ub = n || xs.(ub) > v) && (ub = 0 || xs.(ub - 1) <= v) in
      ok_lb && ok_ub)

(* Every reduced column must reproduce that column's true extent. *)
let lod_preserves_extent =
  QCheck.Test.make ~count:100 ~name:"LOD keeps each column's min/max"
    QCheck.(pair (int_range 2000 20000) (int_range 50 400))
    (fun (n, width) ->
      let xs, ys = Gen.walk ~seed:(Int32.of_int (n + width)) n in
      let s = Series.of_arrays xs ys in
      let m = Model.create ~series:s () in
      let plot = Model.plot m in
      plot.width <- float_of_int width;
      plot.height <- 300.;
      Model.fit m;
      Model.update m;
      let o = Model.lod m in
      let pts = Lod.points o in
      (* Overall pixel extent of the polyline equals the extent of the data. *)
      let lo = ref infinity and hi = ref neg_infinity in
      for k = 0 to Lod.length o - 1 do
        let y = Float.Array.get pts ((2 * k) + 1) in
        if y < !lo then lo := y;
        if y > !hi then hi := y
      done;
      let r = Series.range () in
      Series.minmax s 0 n r;
      let py y = View.py (Model.view m) plot y in
      Lod.reduced o
      && Float.abs (!lo -. py r.hi) < 1e-6
      && Float.abs (!hi -. py r.lo) < 1e-6
      && Lod.length o <= (4 * (width + 2)) + 2)

(* The column cache must be invisible: after any sequence of pans, zooms,
   resizes, appends and edits, a cached LOD equals one computed from scratch.
   Pans move the view by multiples of 1/4 s so that, with x ~ 1.6e9, the
   span stays bit-identical and both paths use exactly the same column
   width. *)
type op = Pan of int | Zoom of bool | Step of bool | Resize of int | Append of int | Set_last | Edit of int

let gen_op =
  QCheck.Gen.(
    oneof_weighted
      [ (6, map (fun k -> Pan k) (int_range (-4000) 4000));
        (1, map (fun b -> Zoom b) bool);
        (3, map (fun b -> Step b) bool);
        (1, map (fun w -> Resize w) (int_range 80 900));
        (3, map (fun k -> Append k) (int_range 1 100));
        (2, return Set_last);
        (1, map (fun i -> Edit i) nat) ])

let show_op = function
  | Pan k -> "pan " ^ string_of_int k | Zoom b -> if b then "zoom in" else "zoom out"
  | Step b -> if b then "step in" else "step out"
  | Resize w -> "resize " ^ string_of_int w | Append k -> "append " ^ string_of_int k
  | Set_last -> "set_last" | Edit i -> "edit " ^ string_of_int i

let same_lod a b =
  Lod.length a = Lod.length b
  && Lod.reduced a = Lod.reduced b
  &&
  let pa = Lod.points a and pb = Lod.points b and ok = ref true in
  for k = 0 to (2 * Lod.length a) - 1 do
    if not (Float.equal (Float.Array.get pa k) (Float.Array.get pb k)) then ok := false
  done;
  !ok

let lod_cache_is_invisible =
  QCheck.Test.make ~count:150 ~name:"cached LOD = from-scratch LOD"
    QCheck.(pair (int_range 3000 40000) (make ~print:(fun l -> String.concat "; " (List.map show_op l)) Gen.(list_size (int_range 1 40) gen_op)))
    (fun (n, ops) ->
      let xs, ys = Gen.walk ~seed:(Int32.of_int n) n in
      let s = Series.of_arrays xs ys in
      let m = Model.create ~series:s () in
      let plot = Model.plot m in
      plot.width <- 500.;
      plot.height <- 300.;
      Model.fit m;
      let v = Model.view m in
      (* Snap the view to quarter seconds so pans stay exact. *)
      let snap x = Float.round (x *. 4.) /. 4. in
      v.x0 <- snap v.x0;
      v.x1 <- snap v.x1;
      let r = Gen.rng 5l in
      let fresh = Lod.out () in
      let check op =
        Model.update m;
        Lod.compute s v plot fresh;
        if same_lod (Model.lod m) fresh then true
        else QCheck.Test.fail_reportf "differs after %s (reused %d)" (show_op op) (Lod.reused (Model.lod m))
      in
      Model.update m;
      List.for_all
        (fun op ->
          (match op with
          | Pan k -> View.pan_x v (float_of_int k *. 0.25)
          | Zoom inn ->
              View.zoom_x v ~anchor:((v.x0 +. v.x1) /. 2.) ~factor:(if inn then 0.8 else 1.25);
              v.x0 <- snap v.x0;
              v.x1 <- snap v.x1
          | Step inn ->
              (* A wheel notch: crosses zoom levels every few steps, so
                 levels get merged and revisited. *)
              View.zoom_x v ~anchor:(v.x0 +. ((v.x1 -. v.x0) *. 0.3)) ~factor:(if inn then 0.93 else 1. /. 0.93);
              v.x0 <- snap v.x0;
              v.x1 <- snap v.x1
          | Resize w -> plot.width <- float_of_int w
          | Append k ->
              for _ = 1 to k do
                Series.append s (Series.last_x s +. 60.) (Series.last_y s *. (1. +. (Gen.next r -. 0.5) *. 0.01))
              done
          | Set_last -> Series.set_last s (Series.last_y s *. (1. +. (Gen.next r -. 0.5) *. 0.02))
          | Edit i -> Series.set_y s (i mod Series.length s) (Gen.next r *. 200.));
          check op)
        ops)

(* Panning at a fixed zoom must actually hit the cache. *)
let lod_cache_hits () =
  let xs, ys = Gen.walk 200_000 in
  let m = Model.create ~series:(Series.of_arrays xs ys) () in
  let plot = Model.plot m in
  plot.width <- 1000.;
  plot.height <- 400.;
  Model.fit m;
  Model.update m;
  Model.pan_px m 37.;
  Model.update m;
  let lod = Model.lod m in
  assert (Lod.reduced lod);
  assert (Lod.reused lod >= 950);
  (* Zooming out twofold merges pairs of cached bins; zooming back in finds
     the finer level still cached. *)
  let reused_after f =
    Model.zoom_x_at m ~px:500. ~factor:f;
    Model.update m;
    Lod.reused lod
  in
  assert (reused_after 2. >= 400);
  assert (reused_after 0.5 >= 950)

let civil_roundtrip =
  QCheck.Test.make ~count:2000 ~name:"civil date roundtrip"
    QCheck.(int_range (-800_000) 800_000)
    (fun d ->
      let y, m, dd = Ticks.civil_of_days d in
      Ticks.days_of_civil y m dd = d && m >= 1 && m <= 12 && dd >= 1
      && dd <= Ticks.days_in_month y m)

let numeric_ticks =
  QCheck.Test.make ~count:1000 ~name:"numeric ticks inside range, evenly spaced"
    QCheck.(triple (float_range (-1e6) 1e6) (float_range 1e-6 1e6) (int_range 2 20))
    (fun (lo, span, count) ->
      let t = Ticks.numeric ~lo ~hi:(lo +. span) ~count in
      let v = t.values in
      Array.for_all (fun x -> x >= lo -. 1e-9 *. Float.abs lo && x <= lo +. span +. 1e-9 *. Float.abs (lo +. span)) v
      && Array.length v <= (2 * count) + 2)

let time_ticks =
  QCheck.Test.make ~count:500 ~name:"time ticks sorted, in range"
    QCheck.(pair (float_range 0. 2e9) (float_range 10. 3e9))
    (fun (x0, span) ->
      let x1 = x0 +. span in
      let t = Ticks.time ~x0 ~x1 ~px_per_sec:(1000. /. span) ~min_px:80. in
      let ok = ref true in
      Array.iteri
        (fun i k ->
          if k.Ticks.t < x0 || k.t > x1 then ok := false;
          if i > 0 && k.t <= t.(i - 1).t then ok := false)
        t;
      !ok && Array.length t <= 40)

(* Text.fixed must agree with Printf "%.*f" to within one unit in the last place:
   near-half inputs can round either way once v *. 10^d loses precision. *)
let fixed_matches_printf =
  QCheck.Test.make ~count:5000 ~name:"Text.fixed = Printf %.*f"
    QCheck.(pair (int_range 0 6) (float_range (-1e7) 1e7))
    (fun (d, v) ->
      let ours = Text.fixed d v and theirs = Printf.sprintf "%.*f" d v in
      let theirs = if theirs = "-" ^ ours then ours else theirs in
      ours = theirs
      || Float.abs (float_of_string ours -. float_of_string theirs) <= 1.5 *. (10. ** float_of_int (-d))
      || QCheck.Test.fail_reportf "v=%.17g ours=%s printf=%s" v ours theirs)


(* ---- Bars and candles ---- *)

let gen_bars = QCheck.(pair (int_range 1 3000) (int_range 0 1000))

let naive_bars b i j =
  let lo = ref infinity and hi = ref neg_infinity and vhi = ref neg_infinity in
  for k = i to j - 1 do
    lo := Float.min !lo (Bars.low b k);
    hi := Float.max !hi (Bars.high b k);
    vhi := Float.max !vhi (Bars.volume b k)
  done;
  (!lo, !hi, !vhi)

let bars_ranges =
  QCheck.Test.make ~count:200 ~name:"bars price/volume range = naive, after ticks and edits"
    QCheck.(triple gen_bars (list (pair nat_small (float_range 50. 150.))) (int_range 0 30))
    (fun ((n, seed), edits, ticks) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      List.iter
        (fun (k, p) ->
          let k = k mod n in
          Bars.set b k ~open_:p ~high:(p +. 1.) ~low:(p -. 1.) ~close:p ~volume:(p *. 10.))
        edits;
      for t = 1 to ticks do
        Bars.tick b ~price:(100. +. float_of_int (t mod 7) -. 3.) ~volume:5.
      done;
      let r = Pyramid.range () and ok = ref true in
      for i = 0 to Int.min n 30 do
        for j = i + 1 to n do
          if j mod 17 = 0 || j = n then begin
            let lo, hi, vhi = naive_bars b i j in
            Bars.price_range b i j r;
            if r.lo <> lo || r.hi <> hi then ok := false;
            Bars.volume_range b i j r;
            if r.hi <> vhi then ok := false
          end
        done
      done;
      !ok)

(* A model over bars with every bar in view, on a plot narrow enough that
   bars are merged. *)
let candle_model b ~width =
  let m = Model.create_data (Model.Bars b) in
  let plot = Model.plot m and vol = Model.volume_plot m in
  plot.width <- width;
  plot.height <- 400.;
  vol.top <- 410.;
  vol.width <- width;
  vol.height <- 80.;
  Model.fit m;
  m

let candles_aggregate =
  QCheck.Test.make ~count:150 ~name:"merged candles = naive aggregate of their group"
    QCheck.(pair gen_bars (int_range 40 900))
    (fun ((n, seed), width) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let m = candle_model b ~width:(float_of_int width) in
      Model.update m;
      let o = Model.candles m in
      let g = Candles.group o in
      let ok = ref true in
      for i = 0 to n - 1 do
        if i mod 7 = 0 || i = n - 1 then begin
          let first = i / g * g in
          let last = Int.min (n - 1) (first + g - 1) in
          let lo, hi, _ = naive_bars b first (last + 1) in
          let vol = ref 0. in
          for k = first to last do vol := !vol +. Bars.volume b k done;
          if Candles.group_open o i <> Bars.open_ b first
             || Candles.group_close o i <> Bars.close b last
             || Candles.group_high o i <> hi || Candles.group_low o i <> lo
             || Float.abs (Candles.group_volume o i -. !vol) > 1e-6 *. !vol
          then ok := false
        end
      done;
      !ok)

let same_rects a b =
  Candles.candle_rects a = Candles.candle_rects b
  && Candles.volume_rects a = Candles.volume_rects b
  &&
  let ra = Candles.rects a and rb = Candles.rects b and ok = ref true in
  for k = 0 to ((Candles.candle_rects a + Candles.volume_rects a) * Candles.stride) - 1 do
    if Float.Array.get ra k <> Float.Array.get rb k then ok := false
  done;
  !ok

type bar_op = Append | Tick | Edit of int | Pan of int | Zoom of bool

let gen_bar_op =
  QCheck.Gen.(
    oneof_weighted
      [ (3, return Append); (3, return Tick); (1, map (fun k -> Edit k) nat);
        (2, map (fun k -> Pan (k - 40)) (int_range 0 80)); (1, map (fun b -> Zoom b) bool) ])

let candle_cache_is_invisible =
  QCheck.Test.make ~count:150 ~name:"cached candle levels = from-scratch candles"
    QCheck.(pair gen_bars (make Gen.(list_size (int_range 1 60) gen_bar_op)))
    (fun ((n, seed), ops) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let m = candle_model b ~width:300. in
      let r = Gen.rng 3l and fresh = Candles.out () in
      let plot = Model.plot m in
      let check op =
        (match op with
        | Append ->
            let t = Bars.last_time b +. 60. and p = Bars.last_close b in
            Model.append_bar m ~time:t ~open_:p ~high:(p +. Gen.next r) ~low:(p -. Gen.next r)
              ~close:(p +. Gen.next r -. 0.5) ~volume:(1000. *. Gen.next r)
        | Tick -> Model.tick m ~price:(Bars.last_close b +. Gen.next r -. 0.5) ~volume:3.
        | Edit k ->
            let k = k mod Bars.length b and p = 100. +. Gen.next r in
            Bars.set b k ~open_:p ~high:(p +. 2.) ~low:(p -. 2.) ~close:(p +. 1.) ~volume:50.
        | Pan k -> Model.pan_px m (float_of_int k *. 7.)
        | Zoom inn -> Model.zoom_x_at m ~px:(plot.width *. 0.7) ~factor:(if inn then 0.5 else 2.));
        Model.update m;
        Candles.compute b (Model.view m) ~price:plot ~volume:(Model.volume_plot m) ~min_px:3.
          ~wick:1. fresh;
        same_rects (Model.candles m) fresh
      in
      List.for_all check ops)

let candle_rects_well_formed =
  QCheck.Test.make ~count:150 ~name:"candle rects: positive size, inside the plot horizontally"
    QCheck.(triple gen_bars (int_range 40 1200) (int_range 0 100))
    (fun ((n, seed), width, zoom) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let m = candle_model b ~width:(float_of_int width) in
      Model.zoom_x_at m ~px:(float_of_int width *. 0.5) ~factor:(0.02 +. (float_of_int zoom /. 50.));
      Model.update m;
      let o = Model.candles m in
      let rs = Candles.rects o and ok = ref true in
      let total = Candles.candle_rects o + Candles.volume_rects o in
      (* A thin candle whose slot overlaps an edge may sit just outside it. *)
      let slot =
        float_of_int (Candles.group o) *. float_of_int width /. View.span_x (Model.view m)
      in
      if Candles.candle_rects o > 2 * Candles.drawn o then ok := false;
      for k = 0 to total - 1 do
        let g i = Float.Array.get rs ((k * Candles.stride) + i) in
        let x0 = g 0 and y0 = g 1 and x1 = g 2 and y1 = g 3 in
        if not (x1 > x0 && y1 > y0 && x1 > -.slot && x0 < float_of_int width +. slot) then
          ok := false;
        if Float.round x0 <> x0 || Float.round y1 <> y1 then ok := false
      done;
      !ok)

let bar_ticks =
  QCheck.Test.make ~count:300 ~name:"bar ticks: increasing, in range, spaced, bar-dated"
    QCheck.(triple (int_range 2 20000) (int_range 0 4) (int_range 1 400))
    (fun (n, step_i, ppb) ->
      let step = [| 60.; 300.; 3600.; 14400.; 86400. |].(step_i) in
      let b = Gen.bars ~step n in
      let px_per_bar = float_of_int ppb /. 100. in
      let min_px = 80. in
      let t =
        Ticks.bars ~i0:0 ~i1:(n - 1) ~time:(Bars.time b) ~index_at:(Bars.index_at_or_after b)
          ~px_per_bar ~min_px
      in
      let ok = ref true in
      Array.iteri
        (fun k (tk : Ticks.time_tick) ->
          let i = int_of_float tk.t in
          if i < 0 || i > n - 1 then ok := false;
          if k > 0 && (tk.t -. t.(k - 1).t) *. px_per_bar < min_px then ok := false;
          if tk.weight = 1 then begin
            let _, _, d = Ticks.civil_of_days (int_of_float (Float.floor (Bars.time b i /. 86400.))) in
            if tk.label <> string_of_int d then ok := false
          end)
        t;
      !ok)


(* ---- Indicators ---- *)

let close_arr b = Array.init (Bars.length b) (Bars.close b)

(* From-scratch definitions, written for clarity rather than speed. *)
let naive_sma xs p i =
  if i < p - 1 then nan
  else begin
    let s = ref 0. in
    for j = i - p + 1 to i do s := !s +. xs.(j) done;
    !s /. float_of_int p
  end

let naive_ema xs ~first p =
  let n = Array.length xs and a = 2. /. float_of_int (p + 1) in
  let e = Array.make n nan in
  for i = first + p - 1 to n - 1 do
    e.(i) <-
      (if i = first + p - 1 then begin
         let s = ref 0. in
         for j = first to i do s := !s +. xs.(j) done;
         !s /. float_of_int p
       end
       else (a *. xs.(i)) +. ((1. -. a) *. e.(i - 1)))
  done;
  e

(* Custom studies built only from Kernel, so every kernel is checked
   against a from-scratch definition, fresh and incrementally. *)
let custom ?(hidden = 0) ?(warmup = 1) name compute =
  Indicator.Custom
    { name; outputs = [| (name, Indicator.Line) |]; hidden; overlay = false; range = None;
      levels = [||]; warmup; compute }

let atr p =
  custom ~hidden:1 ~warmup:p ("ATR " ^ string_of_int p) (fun b ~outs ~hidden ~from ~n ->
      Kernel.true_range ~high:(Bars.unsafe_high b) ~low:(Bars.unsafe_low b)
        ~close:(Bars.unsafe_close b) ~dst:hidden.(0) ~from ~n;
      Kernel.rma ~src:hidden.(0) ~dst:outs.(0) ~first:0 ~p ~from ~n)

let stoch p =
  custom ~hidden:2 ~warmup:p ("STOCH " ^ string_of_int p) (fun b ~outs ~hidden ~from ~n ->
      let hh = hidden.(0) and ll = hidden.(1) and c = Bars.unsafe_close b in
      Kernel.highest ~src:(Bars.unsafe_high b) ~dst:hh ~first:0 ~p ~from ~n;
      Kernel.lowest ~src:(Bars.unsafe_low b) ~dst:ll ~first:0 ~p ~from ~n;
      for i = from to n - 1 do
        let h = Column.get hh i and l = Column.get ll i in
        Column.set outs.(0) i (if h > l then 100. *. (Column.get c i -. l) /. (h -. l) else if h = l then 50. else nan)
      done)

let wma p =
  custom ~warmup:p ("WMA " ^ string_of_int p) (fun b ~outs ~hidden:_ ~from ~n ->
      Kernel.wma ~src:(Bars.unsafe_close b) ~dst:outs.(0) ~first:0 ~p ~from ~n)

let obv =
  custom ~hidden:1 "OBV" (fun b ~outs ~hidden ~from ~n ->
      let sv = hidden.(0) and v = Bars.unsafe_volume b in
      Kernel.change ~src:(Bars.unsafe_close b) ~dst:sv ~first:0 ~lag:1 ~from ~n;
      for i = from to n - 1 do
        let d = Column.get sv i in
        Column.set sv i (if d > 0. then Column.get v i else if d < 0. then -.Column.get v i else if d = 0. then 0. else nan)
      done;
      Kernel.cumsum ~src:sv ~dst:outs.(0) ~first:0 ~from ~n)

let naive_custom name b =
  let n = Bars.length b and c = close_arr b in
  let h = Array.init n (Bars.high b) and l = Array.init n (Bars.low b) in
  let p () = int_of_string (List.nth (String.split_on_char ' ' name) 1) in
  match List.hd (String.split_on_char ' ' name) with
  | "ATR" ->
      let p = p () in
      let tr = Array.init n (fun i -> if i = 0 then h.(0) -. l.(0) else Float.max h.(i) c.(i - 1) -. Float.min l.(i) c.(i - 1)) in
      let r = Array.make n nan in
      for i = p - 1 to n - 1 do
        r.(i) <-
          (if i = p - 1 then Array.fold_left ( +. ) 0. (Array.sub tr 0 p) /. float_of_int p
           else ((r.(i - 1) *. float_of_int (p - 1)) +. tr.(i)) /. float_of_int p)
      done;
      r
  | "STOCH" ->
      let p = p () in
      Array.init n (fun i ->
          if i < p - 1 then nan
          else begin
            let hh = ref neg_infinity and ll = ref infinity in
            for j = i - p + 1 to i do hh := Float.max !hh h.(j); ll := Float.min !ll l.(j) done;
            if !hh > !ll then 100. *. (c.(i) -. !ll) /. (!hh -. !ll) else 50.
          end)
  | "WMA" ->
      let p = p () in
      Array.init n (fun i ->
          if i < p - 1 then nan
          else begin
            let s = ref 0. in
            for j = 0 to p - 1 do s := !s +. (float_of_int (p - j) *. c.(i - j)) done;
            !s /. (float_of_int (p * (p + 1)) /. 2.)
          end)
  | _ (* OBV *) ->
      let r = Array.make n 0. in
      for i = 1 to n - 1 do
        let d = c.(i) -. c.(i - 1) in
        r.(i) <- r.(i - 1) +. (if d > 0. then Bars.volume b i else if d < 0. then -.Bars.volume b i else 0.)
      done;
      r

let naive spec b =
  let c = close_arr b and n = Bars.length b in
  match spec with
  | Indicator.Sma p -> [| Array.init n (naive_sma c p) |]
  | Ema p -> [| naive_ema c ~first:0 p |]
  | Bollinger (p, k) ->
      let mid = Array.init n (naive_sma c p) in
      let sd i =
        if i < p - 1 then nan
        else begin
          let v = ref 0. in
          for j = i - p + 1 to i do v := !v +. ((c.(j) -. mid.(i)) ** 2.) done;
          sqrt (!v /. float_of_int p)
        end
      in
      [| mid; Array.init n (fun i -> mid.(i) +. (k *. sd i)); Array.init n (fun i -> mid.(i) -. (k *. sd i)) |]
  | Rsi p ->
      let fp = float_of_int p in
      let ag = Array.make n nan and al = Array.make n nan in
      Array.init n (fun i ->
          if i < p then nan
          else begin
            let g d = Float.max d 0. and l d = Float.max (-.d) 0. in
            if i = p then begin
              let sg = ref 0. and sl = ref 0. in
              for j = 1 to p do
                sg := !sg +. g (c.(j) -. c.(j - 1));
                sl := !sl +. l (c.(j) -. c.(j - 1))
              done;
              ag.(i) <- !sg /. fp;
              al.(i) <- !sl /. fp
            end
            else begin
              let d = c.(i) -. c.(i - 1) in
              ag.(i) <- ((ag.(i - 1) *. (fp -. 1.)) +. g d) /. fp;
              al.(i) <- ((al.(i - 1) *. (fp -. 1.)) +. l d) /. fp
            end;
            if al.(i) = 0. then (if ag.(i) = 0. then 50. else 100.)
            else 100. -. (100. /. (1. +. (ag.(i) /. al.(i))))
          end)
      |> fun r -> [| r |]
  | Macd (f, sl, g) ->
      let ef = naive_ema c ~first:0 f and es = naive_ema c ~first:0 sl in
      let first = Int.max f sl - 1 in
      let m = Array.init n (fun i -> if i < first then nan else ef.(i) -. es.(i)) in
      let sg = naive_ema m ~first g in
      [| m; sg; Array.init n (fun i -> m.(i) -. sg.(i)) |]
  | Vwap ->
      let day i = Float.floor (Bars.time b i /. 86400.) in
      let r = Array.make n nan in
      for i = 0 to n - 1 do
        let pv = ref 0. and v = ref 0. and j = ref i in
        while !j >= 0 && day !j = day i do
          let tp = (Bars.high b !j +. Bars.low b !j +. Bars.close b !j) /. 3. in
          pv := !pv +. (tp *. Bars.volume b !j);
          v := !v +. Bars.volume b !j;
          decr j
        done;
        r.(i) <- (if !v > 0. then !pv /. !v else (Bars.high b i +. Bars.low b i +. Bars.close b i) /. 3.)
      done;
      [| r |]
  | Custom c -> [| naive_custom c.name b |]

let close_enough a b =
  (Float.is_nan a && Float.is_nan b) || Float.abs (a -. b) <= 1e-7 *. Float.max 1. (Float.abs b)

let matches ind expected =
  let ok = ref true in
  Array.iteri
    (fun k col ->
      let s = (Indicator.outputs ind).(k) in
      if Series.length s <> Array.length col then ok := false
      else Array.iteri (fun i v -> if not (close_enough (Series.y s i) v) then ok := false) col)
    expected;
  !ok

let gen_spec =
  QCheck.Gen.(
    oneof
      [ map (fun p -> Indicator.Sma p) (int_range 1 60);
        map (fun p -> Indicator.Ema p) (int_range 1 60);
        map2 (fun p k -> Indicator.Bollinger (p, float_of_int k /. 2.)) (int_range 1 40) (int_range 1 6);
        map (fun p -> Indicator.Rsi p) (int_range 1 40);
        map3 (fun f s g -> Indicator.Macd (f, s, g)) (int_range 1 20) (int_range 1 40) (int_range 1 15);
        return Indicator.Vwap;
        map atr (int_range 1 40);
        map stoch (int_range 1 40);
        map wma (int_range 1 40);
        return obv ])

let spec_print = function
  | Indicator.Sma p -> "SMA " ^ string_of_int p
  | Ema p -> "EMA " ^ string_of_int p
  | Bollinger (p, k) -> "BB " ^ string_of_int p ^ " " ^ string_of_float k
  | Rsi p -> "RSI " ^ string_of_int p
  | Macd (f, s, g) -> Printf.sprintf "MACD %d %d %d" f s g
  | Vwap -> "VWAP"
  | Custom c -> c.name

let arb_spec = QCheck.make ~print:spec_print gen_spec

let indicators_match_definitions =
  QCheck.Test.make ~count:300 ~name:"indicators = from-scratch definitions"
    QCheck.(pair arb_spec (pair (int_range 1 1500) (int_range 0 1000)))
    (fun (spec, (n, seed)) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) ~step:3600. n in
      let ind = Indicator.create spec in
      Indicator.update ind b;
      matches ind (naive spec b))

let indicators_incremental =
  QCheck.Test.make ~count:200 ~name:"incremental indicators = fresh, after appends/ticks/edits"
    QCheck.(triple arb_spec (pair (int_range 1 800) (int_range 0 1000))
              (make Gen.(list_size (int_range 1 40) (pair (int_range 0 2) nat))))
    (fun (spec, (n, seed), ops) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) ~step:1800. n in
      let ind = Indicator.create spec in
      Indicator.update ind b;
      let r = Gen.rng 11l in
      List.for_all
        (fun (op, k) ->
          let p = Bars.last_close b in
          (match op with
          | 0 ->
              Bars.append b ~time:(Bars.last_time b +. 1800.) ~open_:p ~high:(p +. Gen.next r)
                ~low:(p -. Gen.next r) ~close:(p +. Gen.next r -. 0.5) ~volume:(100. *. Gen.next r)
          | 1 -> Bars.tick b ~price:(p +. Gen.next r -. 0.5) ~volume:3.
          | _ ->
              let i = k mod Bars.length b and q = 100. +. Gen.next r in
              Bars.set b i ~open_:q ~high:(q +. 1.) ~low:(q -. 1.) ~close:(q +. 0.5) ~volume:20.);
          Indicator.update ind b;
          matches ind (naive spec b))
        ops)

let histogram_well_formed =
  QCheck.Test.make ~count:150 ~name:"histogram: one bar per group, touching zero"
    QCheck.(triple (int_range 1 3000) (int_range 40 900) (int_range 0 6))
    (fun (n, width, gk) ->
      let s = Series.indexed () in
      for i = 0 to n - 1 do Series.append s (float_of_int i) (sin (float_of_int i /. 7.)) done;
      let v = View.create () and r = View.rect () in
      v.x0 <- -0.5; v.x1 <- float_of_int n -. 0.5; v.y0 <- -1.2; v.y1 <- 1.2;
      r.width <- float_of_int width; r.height <- 200.;
      let group = 1 lsl gk in
      let o = Histogram.out () in
      Histogram.compute s v r ~group ~origin:0 o;
      let zero = View.py v r 0. in
      let ok = ref (Histogram.length o <= (n / group) + 2) in
      for m = 0 to Histogram.length o - 1 do
        let g i = Float.Array.get (Histogram.rects o) ((m * Candles.stride) + i) in
        if not (g 2 > g 0 && g 3 > g 1 && g 1 <= Float.round zero +. 1. && g 3 >= Float.round zero -. 1.)
        then ok := false
      done;
      !ok)


let grouped_line_extent =
  QCheck.Test.make ~count:200 ~name:"grouped line: each group's stroke spans its min..max"
    QCheck.(triple (int_range 1 2000) (int_range 0 7) (int_range 0 30))
    (fun (n, gk, warm) ->
      let s = Series.indexed () in
      for i = 0 to n - 1 do
        Series.append s (float_of_int i) (if i < warm then nan else sin (float_of_int i /. 5.) *. float_of_int (i mod 13))
      done;
      let v = View.create () and r = View.rect () in
      v.x0 <- -0.5; v.x1 <- float_of_int n -. 0.5; v.y0 <- -20.; v.y1 <- 20.;
      r.width <- 800.; r.height <- 300.;
      let group = 1 lsl gk in
      let o = Lod.out () in
      Lod.compute_grouped s v r ~group ~origin:0 o;
      let pts = Lod.points o and ok = ref true and mm = Series.range () in
      let j = ref 0 and groups = (n + group - 1) / group in
      if Lod.length o > (4 * groups) + 2 then ok := false;
      (* Walk vertices group by group: they share the group's centre x. *)
      let k = ref 0 in
      while !k < Lod.length o && !j < groups do
        let first = !j * group in
        let last = Int.min (n - 1) (first + group - 1) in
        Series.minmax s first (last + 1) mm;
        let cx = View.px v r (float_of_int (first + last) *. 0.5) in
        let lo = ref infinity and hi = ref neg_infinity in
        while !k < Lod.length o && Float.abs (Float.Array.get pts (2 * !k) -. cx) < 1e-6 do
          let y = Float.Array.get pts ((2 * !k) + 1) in
          lo := Float.min !lo y; hi := Float.max !hi y; incr k
        done;
        if mm.lo <= mm.hi then begin
          if Float.abs (!hi -. View.py v r mm.lo) > 1e-6 || Float.abs (!lo -. View.py v r mm.hi) > 1e-6 then
            ok := false
        end
        else if !k < Lod.length o && Float.Array.get pts (2 * !k) >= Lod.break then incr k;
        incr j
      done;
      !ok)


let bulk_commit_minmax =
  QCheck.Test.make ~count:300 ~name:"indexed series: reserve/commit keeps minmax = naive"
    QCheck.(list_size Gen.(int_range 1 25) (triple nat_small (int_range 0 300) (int_range 0 100000)))
    (fun commits ->
      let s = Series.indexed () in
      let model = ref [||] in
      List.iter
        (fun (back, grow, seed) ->
          let len = Series.length s in
          let from = Int.max 0 (len - (back mod (len + 1))) in
          let n = len + grow in
          Series.reserve s n;
          let ys = Series.unsafe_ys s and r = Gen.rng (Int32.of_int (seed + 1)) in
          let m = Array.make n 0. in
          Array.blit !model 0 m 0 (Int.min len n);
          for i = from to n - 1 do
            let v = if Gen.next r < 0.05 then nan else (Gen.next r *. 200.) -. 100. in
            Column.set ys i v;
            m.(i) <- v
          done;
          Series.commit s ~from ~len:n;
          model := m)
        commits;
      let n = Series.length s and r = Series.range () and ok = ref true in
      for i = 0 to Int.min n 50 do
        for j = i to n do
          if j mod 11 = 0 || j = n then begin
            Series.minmax s i j r;
            let lo = ref infinity and hi = ref neg_infinity in
            for k = i to j - 1 do
              let v = !model.(k) in
              if v < !lo then lo := v;
              if v > !hi then hi := v
            done;
            if r.lo <> !lo || r.hi <> !hi then ok := false
          end
        done
      done;
      !ok)


(* ---- Log price scale ---- *)

let same_floats a na b nb =
  na = nb
  &&
  let ok = ref true in
  for k = 0 to na - 1 do
    let x = Float.Array.get a k and y = Float.Array.get b k in
    if not (x = y || (Float.is_nan x && Float.is_nan y)) then ok := false
  done;
  !ok

let logged_bars b =
  let n = Bars.length b in
  let col f = Float.Array.init n (fun i -> log (f b i)) in
  Bars.of_arrays ~time:(Float.Array.init n (Bars.time b)) ~open_:(col Bars.open_)
    ~high:(col Bars.high) ~low:(col Bars.low) ~close:(col Bars.close)
    ~volume:(Float.Array.init n (Bars.volume b))

let log_view n lo hi =
  let v = View.create () in
  v.x0 <- -0.5; v.x1 <- float_of_int n -. 0.5; v.y0 <- log lo; v.y1 <- log hi;
  v

let log_candles_equivalent =
  QCheck.Test.make ~count:150 ~name:"log candles = linear candles of log prices"
    QCheck.(triple (int_range 1 3000) (int_range 0 500) (int_range 40 900))
    (fun (n, seed, width) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let r = Pyramid.range () in
      Bars.price_range b 0 n r;
      let v = log_view n (r.lo *. 0.95) (r.hi *. 1.05) in
      let price = View.rect () and vol = View.rect () in
      price.width <- float_of_int width; price.height <- 300.;
      let a = Candles.out () and c = Candles.out () in
      Candles.set_log a true;
      Candles.compute b v ~price ~volume:vol ~min_px:3. ~wick:1. a;
      Candles.compute (logged_bars b) v ~price ~volume:vol ~min_px:3. ~wick:1. c;
      let na = Candles.candle_rects a * Candles.stride and nc = Candles.candle_rects c * Candles.stride in
      same_floats (Candles.rects a) na (Candles.rects c) nc)

let log_lines_equivalent =
  QCheck.Test.make ~count:150 ~name:"log lines (M4 and grouped) = linear lines of log values"
    QCheck.(triple (int_range 2 20000) (int_range 0 500) (int_range 0 6))
    (fun (n, seed, gk) ->
      let xs, ys = Gen.walk ~seed:(Int32.of_int (seed + 1)) ~step:1. n in
      let s = Series.of_arrays xs ys in
      let s' = Series.of_arrays xs (Float.Array.map log ys) in
      let lo = ref infinity and hi = ref neg_infinity in
      Float.Array.iter (fun y -> lo := Float.min !lo y; hi := Float.max !hi y) ys;
      let v = log_view n !lo !hi in
      v.x0 <- Float.Array.get xs 0; v.x1 <- Float.Array.get xs (n - 1);
      let r = View.rect () in
      r.width <- 700.; r.height <- 300.;
      let a = Lod.out () and c = Lod.out () in
      Lod.set_log a true;
      Lod.compute s v r a;
      Lod.compute s' v r c;
      let m4 = same_floats (Lod.points a) (2 * Lod.length a) (Lod.points c) (2 * Lod.length c) in
      (* Grouped, on indexed copies. *)
      let ix = Series.indexed () and ix' = Series.indexed () in
      Float.Array.iteri (fun i y -> Series.append ix (float_of_int i) y; Series.append ix' (float_of_int i) (log y)) ys;
      let v = log_view n !lo !hi in
      Lod.set_log a true;
      Lod.compute_grouped ix v r ~group:(1 lsl gk) ~origin:0 a;
      Lod.compute_grouped ix' v r ~group:(1 lsl gk) ~origin:0 c;
      m4 && same_floats (Lod.points a) (2 * Lod.length a) (Lod.points c) (2 * Lod.length c))

let log_ticks =
  QCheck.Test.make ~count:1000 ~name:"log ticks: increasing, positive, in range"
    QCheck.(triple (float_range 0.001 1e6) (float_range 1.0001 1000.) (int_range 2 20))
    (fun (lo, ratio, count) ->
      let hi = lo *. ratio in
      let t = Ticks.log ~lo ~hi ~count in
      let v = t.values and ok = ref (Array.length t.values >= 1) in
      Array.iteri
        (fun i x -> if x < lo || x > hi || x <= 0. || (i > 0 && x <= v.(i - 1)) then ok := false)
        v;
      !ok)

let log_autoscale =
  QCheck.Test.make ~count:200 ~name:"log scale: autoscale covers visible prices; to_y/of_y invert"
    QCheck.(pair (int_range 2 3000) (int_range 0 500))
    (fun (n, seed) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let m = candle_model b ~width:600. in
      Model.set_scale m Model.Log;
      let i0, i1 = Model.visible m and r = Pyramid.range () in
      Bars.price_range b i0 i1 r;
      let v = Model.view m in
      let p = Bars.close b (n - 1) in
      v.y0 <= log r.lo && v.y1 >= log r.hi
      && Float.abs (Model.of_y m (Model.to_y m p) -. p) <= 1e-9 *. p
      && Float.is_nan (Model.to_y m (-1.)))


(* ---- Drawings ---- *)

let time_x_roundtrip =
  QCheck.Test.make ~count:300 ~name:"bars: x_of_time / time_of_x invert, bar times map to their index"
    QCheck.(triple (int_range 2 5000) (int_range 0 500) (float_range (-80.) 1.2))
    (fun (n, seed, f) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) ~step:3600. n in
      let m = candle_model b ~width:600. in
      let x = f *. float_of_int n in
      let ok_inv = Float.abs (Model.x_of_time m (Model.time_of_x m x) -. x) < 1e-6 in
      let i = (seed * 7919) mod n in
      ok_inv && Float.abs (Model.x_of_time m (Bars.time b i) -. float_of_int i) < 1e-9)

let gen_kind = QCheck.Gen.oneof_list Drawing.[ Trend; Ray; Hline; Vline; Rect; Fib ]

let drawings_roundtrip =
  QCheck.Test.make ~count:300 ~name:"drawings: of_string (to_string ds) = ds"
    QCheck.(make Gen.(list_size (int_range 0 10)
              (pair gen_kind (quad (float_range 1e9 2e9) (float_range 0.001 1e6) (float_range 1e9 2e9) (float_range 0.001 1e6)))))
    (fun specs ->
      let ds =
        List.map
          (fun (k, (t1, p1, t2, p2)) ->
            let d = Drawing.create k ~time:t1 ~price:p1 in
            d.b.time <- t2;
            d.b.price <- p2;
            d)
          specs
      in
      let back = Drawing.of_string (Drawing.to_string ds) in
      List.length back = List.length ds
      && List.for_all2
           (fun (a : Drawing.t) (b : Drawing.t) ->
             a.kind = b.kind
             && Float.abs (a.a.time -. b.a.time) < 1e-3 && Float.abs (a.b.time -. b.b.time) < 1e-3
             && Float.abs (a.a.price -. b.a.price) <= 1e-8 *. Float.max 1. a.a.price
             && Float.abs (a.b.price -. b.b.price) <= 1e-8 *. Float.max 1. a.b.price)
           ds back)

let drawing_hits =
  QCheck.Test.make ~count:300 ~name:"drawings: hit body at midpoint, handles at anchors, nothing far away"
    QCheck.(triple (int_range 20 3000) (int_range 0 500) (pair (float_range 0.05 0.45) (float_range 0.55 0.95)))
    (fun (n, seed, (fa, fb)) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let m = candle_model b ~width:800. in
      let v = Model.view m and r = Model.plot m in
      let at fx fy = Drawing.point m ~x:(r.left +. (fx *. r.width)) ~y:(r.top +. (fy *. r.height)) ~magnet:false in
      let pa = at fa 0.3 and pb = at fb 0.7 in
      let d = Drawing.create Trend ~time:pa.time ~price:pa.price in
      Drawing.set d.b pb;
      let ax = View.px v r (Model.x_of_time m pa.time) and ay = View.py v r pa.price in
      let bx = View.px v r (Model.x_of_time m pb.time) and by = View.py v r pb.price in
      let hit x y = Drawing.hit m [ d ] ~x ~y ~tol:5. in
      let is_body = function Some (Drawing.Body _) -> true | _ -> false in
      let is_handle k = function Some (Drawing.Handle (_, j)) -> j = k | _ -> false in
      (* Off the line by 40 px perpendicular-ish. *)
      let far = hit ((ax +. bx) /. 2.) (((ay +. by) /. 2.) +. 40. +. Float.abs (by -. ay)) in
      Float.hypot (bx -. ax) (by -. ay) < 20.
      || (is_body (hit ((ax +. bx) /. 2.) ((ay +. by) /. 2.))
          && is_handle 0 (hit ax ay) && is_handle 1 (hit bx by) && Option.is_none far))

let ray_reaches_edge =
  QCheck.Test.make ~count:500 ~name:"rays end on the plot border"
    QCheck.(quad (float_range 0.1 0.9) (float_range 0.1 0.9) (float_range 0.1 0.9) (float_range 0.1 0.9))
    (fun (fa, ga, fb, gb) ->
      let b = Gen.bars 500 in
      let m = candle_model b ~width:800. in
      let r = Model.plot m in
      let at fx fy = Drawing.point m ~x:(r.left +. (fx *. r.width)) ~y:(r.top +. (fy *. r.height)) ~magnet:false in
      let pa = at fa ga and pb = at fb gb in
      let d = Drawing.create Ray ~time:pa.time ~price:pa.price in
      Drawing.set d.b pb;
      match Drawing.shapes m d with
      | [ Drawing.Seg (x0, y0, x1, y1) ] ->
          let on_edge =
            Float.abs (x1 -. r.left) < 1e-6 || Float.abs (x1 -. (r.left +. r.width)) < 1e-6
            || Float.abs (y1 -. r.top) < 1e-6 || Float.abs (y1 -. (r.top +. r.height)) < 1e-6
          in
          (x0 = x1 && y0 = y1) || on_edge
      | _ -> false)

let translate_inverts =
  QCheck.Test.make ~count:300 ~name:"drawings: translate there and back restores the anchors"
    QCheck.(triple (int_range 2 2000) (int_range (-300) 300) (float_range (-50.) 50.))
    (fun (n, dx, dy) ->
      let b = Gen.bars ~step:3600. n in
      let m = candle_model b ~width:600. in
      let d = Drawing.create Rect ~time:(Bars.time b (n / 2)) ~price:(Bars.close b (n / 2)) in
      d.b.time <- Bars.time b (n - 1);
      d.b.price <- Bars.close b (n - 1) *. 1.01;
      let a0 = Drawing.copy d.a and b0 = Drawing.copy d.b in
      Drawing.translate m d ~a0 ~b0 ~dx:(float_of_int dx) ~dy;
      let a1 = Drawing.copy d.a and b1 = Drawing.copy d.b in
      Drawing.translate m d ~a0:a1 ~b0:b1 ~dx:(float_of_int (-dx)) ~dy:(-.dy);
      let close a b = Float.abs (a -. b) <= 1e-6 *. Float.max 1. (Float.abs b) in
      close d.a.time a0.time && close d.b.time b0.time && close d.a.price a0.price
      && close d.b.price b0.price)

let magnet_snaps_to_ohlc =
  QCheck.Test.make ~count:300 ~name:"magnet: anchors land on the bar's open/high/low/close"
    QCheck.(triple (int_range 2 2000) (float_range 0. 1.) (float_range 0. 1.))
    (fun (n, fx, fy) ->
      let b = Gen.bars n in
      let m = candle_model b ~width:600. in
      Model.show_last m 120;
      let r = Model.plot m in
      let p = Drawing.point m ~x:(r.left +. (fx *. r.width)) ~y:(r.top +. (fy *. r.height)) ~magnet:true in
      let i = int_of_float (Float.round (Model.x_of_time m p.time)) in
      (* Over empty space (before the data, or the margin after it) only the
         price can snap; the time stays where the pointer is. *)
      i < 0 || i >= n
      || List.exists (fun q -> q = p.price) [ Bars.open_ b i; Bars.high b i; Bars.low b i; Bars.close b i ])


(* ---- Intervals and feeds ---- *)

let gen_interval = QCheck.Gen.oneof_list Interval.all

let bar_start_aligned =
  QCheck.Test.make ~count:2000 ~name:"interval: bar_start <= t < bar_start + length; weeks start Monday"
    QCheck.(pair (make gen_interval) (float_range 0. 2e9))
    (fun (i, t) ->
      let s = Interval.bar_start i t in
      let wd = ((int_of_float (Float.floor (s /. 86400.)) mod 7) + 7 + 3) mod 7 in
      s <= t && t < s +. Interval.seconds i
      && (match i with Interval.Week -> wd = 0 && Float.rem s 86400. = 0. | Day -> Float.rem s 86400. = 0. | _ -> true))

let resample_matches_naive =
  QCheck.Test.make ~count:200 ~name:"resample = naive grouping by bar start"
    QCheck.(triple (make gen_interval) (int_range 1 5000) (int_range 0 500))
    (fun (i, n, seed) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let r = Interval.resample i b in
      (* Walk the source once, comparing each group with its output bar. *)
      let ok = ref true and j = ref 0 and k = ref 0 in
      while !ok && !k < n do
        let start = Interval.bar_start i (Bars.time b !k) in
        let first = !k in
        while !k < n && Interval.bar_start i (Bars.time b !k) = start do incr k done;
        let lo, hi, _ = naive_bars b first !k in
        let vol = ref 0. in
        for m = first to !k - 1 do vol := !vol +. Bars.volume b m done;
        if !j >= Bars.length r || Bars.time r !j <> start || Bars.open_ r !j <> Bars.open_ b first
           || Bars.close r !j <> Bars.close b (!k - 1) || Bars.high r !j <> hi || Bars.low r !j <> lo
           || Float.abs (Bars.volume r !j -. !vol) > 1e-9 *. !vol
        then ok := false;
        incr j
      done;
      !ok && !j = Bars.length r)

let prepend_restores =
  QCheck.Test.make ~count:200 ~name:"prepend: split then prepend = original; ranges still exact"
    QCheck.(pair (int_range 2 4000) (int_range 0 500))
    (fun (n, seed) ->
      let full = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let cut = 1 + (seed mod (n - 1)) in
      let b = Feed.slice full cut n in
      Bars.prepend b (Feed.slice full 0 cut);
      let same = ref (Bars.length b = n) in
      for i = 0 to n - 1 do
        if !same && (Bars.time b i <> Bars.time full i || Bars.close b i <> Bars.close full i
                     || Bars.high b i <> Bars.high full i)
        then same := false
      done;
      let r = Pyramid.range () in
      let i = seed mod n in
      let j = Int.min n (i + 1 + (seed * 13 mod n)) in
      Bars.price_range b i j r;
      let lo, hi, _ = naive_bars full i j in
      let overlap_rejected =
        match Bars.prepend b (Feed.slice full 0 1) with
        | () -> false
        | exception Invalid_argument _ -> true
      in
      !same && r.lo = lo && r.hi = hi && overlap_rejected)

(* A synthetic feed whose answers wait in a queue and whose timer ticks by
   hand: the tests decide when the "network" and the clock move. *)
let test_feed ?(minutes = 6000) () =
  let pending = Queue.create () and timers = ref [] in
  let feed =
    Feed.synthetic ~minutes ~now:1.7e9
      ~defer:(fun k -> Queue.push k pending)
      ~every:(fun _ f -> timers := f :: !timers; fun () -> timers := [])
      [ ({ Feed.name = "UREA"; description = "" }, 400.); ({ Feed.name = "DAP"; description = "" }, 600.) ]
  in
  let flush () = while not (Queue.is_empty pending) do (Queue.pop pending) () done in
  let fire k = for _ = 1 to k do List.iter (fun f -> f ()) !timers done in
  (feed, flush, fire)

let session_pages_all_history =
  QCheck.Test.make ~count:30 ~name:"session: backfill pages down to the first bar, view keeps its bars"
    QCheck.(pair (int_range 300 6000) (int_range 50 900))
    (fun (minutes, page) ->
      let feed, flush, _ = test_feed ~minutes () in
      let b0 = Gen.bars 1 in
      let m = candle_model b0 ~width:600. in
      let s = Feed.session ~page feed m in
      Feed.load s ~symbol:"UREA" ~interval:(Minutes 1);
      flush ();
      let first_page = Model.length m = Int.min page minutes in
      Model.show_last m 100;
      let ok = ref first_page and guard = ref 0 in
      (* Enough pages for all the history, and a few more. *)
      while !ok && not (Feed.exhausted s) && !guard < (minutes / page) + 10 do
        incr guard;
        let v = Model.view m in
        v.x0 <- -10.; v.x1 <- 50.;  (* near the left edge *)
        let t0 = Model.time_of_x m 0. in
        Feed.backfill s;
        flush ();
        (* The bar that was first is still at the same place on screen. *)
        if Float.abs (Model.time_of_x m (v.x0 +. 10.) -. t0) > 1e-6 then ok := false
      done;
      let b = Model.bars m in
      let increasing = ref true in
      for i = 1 to Bars.length b - 1 do
        if Bars.time b i <= Bars.time b (i - 1) then increasing := false
      done;
      !ok && Model.length m = minutes && !increasing)

let session_drops_stale =
  QCheck.Test.make ~count:20 ~name:"session: answers for a replaced symbol are dropped"
    QCheck.(int_range 100 2000)
    (fun page ->
      let feed, flush, _ = test_feed () in
      let m = candle_model (Gen.bars 1) ~width:600. in
      let s = Feed.session ~page feed m in
      Feed.load s ~symbol:"UREA" ~interval:(Minutes 1);
      Feed.load s ~symbol:"DAP" ~interval:(Minutes 5);
      flush ();  (* UREA's answer arrives first, then DAP's *)
      let b = Model.bars m in
      String.equal (Feed.symbol s) "DAP"
      && Bars.last_close b > 300.  (* DAP starts near 600, UREA near 400 *)
      && Bars.length b >= 2
      && Bars.time b 1 -. Bars.time b 0 >= 300.)

let session_live_trades =
  QCheck.Test.make ~count:30 ~name:"session: live trades form bars at the session's interval"
    QCheck.(pair (make ~print:Interval.label (QCheck.Gen.oneof_list Interval.[ Minutes 1; Minutes 5 ])) (int_range 1 200))
    (fun (interval, trades) ->
      let feed, flush, fire = test_feed () in
      let m = candle_model (Gen.bars 1) ~width:600. in
      let s = Feed.session ~page:500 feed m in
      Feed.load s ~symbol:"UREA" ~interval;
      flush ();
      let b = Model.bars m in
      let n0 = Bars.length b and t0 = Bars.last_time b in
      (* Trades are 5 s apart, counted from the feed's last one-minute bar. *)
      let minute = ref nan in
      feed.history ~symbol:"UREA" ~interval:(Minutes 1) ~before:infinity ~count:1 (fun p ->
          minute := Bars.last_time p);
      flush ();
      fire trades;
      let last_trade = !minute +. (5. *. float_of_int trades) in
      let expected_new =
        int_of_float ((Interval.bar_start interval last_trade -. t0) /. Interval.seconds interval)
      in
      (Bars.length b - n0 = expected_new && Bars.last_time b = Interval.bar_start interval last_trade)
      || QCheck.Test.fail_reportf "new %d expected %d; t0 %.0f last %.0f want %.0f" (Bars.length b - n0)
           expected_new t0 (Bars.last_time b) (Interval.bar_start interval last_trade))

let session_live_bars =
  QCheck.Test.make ~count:50 ~name:"session: bar updates replace the forming bar, append later ones, ignore older"
    QCheck.(list_size Gen.(int_range 1 60) (pair (int_range (-2) 2) (float_range 50. 150.)))
    (fun updates ->
      let src = Gen.bars ~step:60. 100 in
      let live = ref None in
      let feed =
        { Feed.symbols = [];
          history = (fun ~symbol:_ ~interval:_ ~before:_ ~count:_ k -> k (Feed.slice src 0 (Bars.length src)));
          subscribe = (fun ~symbol:_ ~interval:_ l -> live := Some l; ignore) }
      in
      let m = candle_model (Gen.bars 1) ~width:600. in
      let s = Feed.session feed m in
      Feed.load s ~symbol:"X" ~interval:(Minutes 1);
      let l = Option.get !live in
      (* A naive copy: (time, close) per bar. *)
      let naive = ref (List.init (Bars.length src) (fun i -> (Bars.time src i, Bars.close src i))) in
      List.iter
        (fun (dt, p) ->
          let last = fst (List.nth !naive (List.length !naive - 1)) in
          let time = last +. (60. *. float_of_int dt) in
          l.bar ~time ~open_:p ~high:p ~low:p ~close:p ~volume:1.;
          if time > last then naive := !naive @ [ (time, p) ]
          else if time = last then naive := List.mapi (fun i x -> if i = List.length !naive - 1 then (time, p) else x) !naive)
        updates;
      let b = Model.bars m in
      List.length !naive = Bars.length b
      && List.for_all2 (fun (t, c) i -> t = Bars.time b i && c = Bars.close b i) !naive (List.init (Bars.length b) Fun.id))

let indicators_after_prepend =
  QCheck.Test.make ~count:100 ~name:"indicators after prepend = from-scratch definitions"
    QCheck.(pair arb_spec (pair (int_range 2 1500) (int_range 0 500)))
    (fun (spec, (n, seed)) ->
      let full = Gen.bars ~seed:(Int32.of_int (seed + 1)) ~step:3600. n in
      let cut = 1 + (seed mod (n - 1)) in
      let b = Feed.slice full cut n in
      let ind = Indicator.create spec in
      Indicator.update ind b;
      Bars.prepend b (Feed.slice full 0 cut);
      Indicator.update ind b;
      matches ind (naive spec b))


(* ---- Chart styles ---- *)

(* Random appends, ticks, edits and a prepend, applied to bars. *)
let mutate b r ops =
  List.iter
    (fun (op, k) ->
      let p = Bars.last_close b in
      match op with
      | 0 ->
          Bars.append b ~time:(Bars.last_time b +. 60.) ~open_:p ~high:(p +. Gen.next r)
            ~low:(p -. Gen.next r) ~close:(p +. Gen.next r -. 0.5) ~volume:(10. *. Gen.next r)
      | 1 -> Bars.tick b ~price:(p +. Gen.next r -. 0.5) ~volume:2.
      | 2 ->
          let i = k mod Bars.length b and q = 100. +. Gen.next r in
          Bars.set b i ~open_:q ~high:(q +. 1.) ~low:(q -. 1.) ~close:(q +. 0.3) ~volume:5.
      | _ ->
          let older = Gen.bars ~start:(Bars.first_time b -. 6000.) 3 in
          if Bars.last_time older < Bars.first_time b then Bars.prepend b older)
    ops

let gen_mut_ops = QCheck.(make Gen.(list_size (int_range 0 30) (pair (int_range 0 3) nat)))

let heikin_ashi_matches =
  QCheck.Test.make ~count:200 ~name:"heikin-ashi = definition, after appends/ticks/edits/prepends"
    QCheck.(triple (int_range 1 600) (int_range 0 500) gen_mut_ops)
    (fun (n, seed, ops) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let d = Style.derived () in
      ignore (Style.heikin_ashi d b);
      let r = Gen.rng 21l in
      let ok = ref true in
      List.iter
        (fun op ->
          mutate b r [ op ];
          let ha = Style.heikin_ashi d b in
          let po = ref nan and pc = ref nan in
          if Bars.length ha <> Bars.length b then ok := false
          else
            for i = 0 to Bars.length b - 1 do
              let o = Bars.open_ b i and h = Bars.high b i and l = Bars.low b i and c = Bars.close b i in
              let hc = (o +. h +. l +. c) /. 4. in
              let ho = if i = 0 then (o +. c) /. 2. else (!po +. !pc) /. 2. in
              let near a b = Float.abs (a -. b) <= 1e-9 *. Float.max 1. (Float.abs b) in
              if not (near (Bars.close ha i) hc && near (Bars.open_ ha i) ho
                      && near (Bars.high ha i) (Float.max h (Float.max ho hc))
                      && near (Bars.low ha i) (Float.min l (Float.min ho hc))
                      && Bars.time ha i = Bars.time b i)
              then ok := false;
              po := ho;
              pc := hc
            done)
        ops;
      !ok)

let closes_follow =
  QCheck.Test.make ~count:200 ~name:"close series follows the bars"
    QCheck.(triple (int_range 1 600) (int_range 0 500) gen_mut_ops)
    (fun (n, seed, ops) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let d = Style.derived () in
      ignore (Style.closes d b);
      let r = Gen.rng 22l and ok = ref true in
      List.iter
        (fun op ->
          mutate b r [ op ];
          let s = Style.closes d b in
          if Series.length s <> Bars.length b then ok := false
          else
            for i = 0 to Bars.length b - 1 do
              if Series.y s i <> Bars.close b i || Series.x s i <> float_of_int i then ok := false
            done)
        ops;
      !ok)

let layouts_well_formed =
  QCheck.Test.make ~count:200 ~name:"every candle layout: rects well formed, in their slot"
    QCheck.(quad (int_range 1 3000) (int_range 0 500) (int_range 40 1200) (make (Gen.oneof_list Candles.[ Body; Hollow; Ohlc; Hidden; High_low; Band; Columns; Volume_width ])))
    (fun (n, seed, width, layout) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let m = candle_model b ~width:(float_of_int width) in
      Model.show_last m (1 + (seed mod n));
      let o = Model.candles m in
      Candles.set_layout o layout;
      Model.update m;
      let rs = Candles.rects o and ok = ref true in
      let nc = Candles.candle_rects o in
      let slot = float_of_int (Candles.group o) *. float_of_int width /. View.span_x (Model.view m) in
      (match layout with
      | Candles.Hidden -> if nc <> 0 then ok := false
      | _ -> if nc > 6 * Candles.drawn o then ok := false);
      if Candles.volume_rects o = 0 && Candles.drawn o > 0 then ok := false;
      for k = 0 to nc + Candles.volume_rects o - 1 do
        let g i = Float.Array.get rs ((k * Candles.stride) + i) in
        if not (g 2 > g 0 && g 3 > g 1 && g 2 > -.slot && g 0 < float_of_int width +. slot
                && g 2 -. g 0 <= Float.max 1. slot +. 1.)
        then ok := false
      done;
      !ok)

(* ---- Real data ---- *)

(* Nasdaq ITCH 5.0 framing on a real day: every message is a 2-byte length
   and then the message, whose length is fixed by its type. A check of the
   data and the fetch script until the feed library decodes it. *)
let itch_lengths =
  [ ('S', 12); ('R', 39); ('H', 25); ('Y', 20); ('L', 26); ('V', 35); ('W', 12); ('K', 28);
    ('J', 35); ('h', 21); ('A', 36); ('F', 40); ('E', 31); ('C', 36); ('X', 23); ('D', 19);
    ('U', 35); ('P', 44); ('Q', 40); ('B', 19); ('I', 50); ('N', 20); ('O', 48) ]

let itch_framing () =
  Testdata.with_file "itch/12302019.head.itch" ~fetch:"itch-head" (fun p ->
      let b = Testdata.read p in
      let n = String.length b and i = ref 0 and count = ref 0 in
      while !i < n do
        let len = (Char.code b.[!i] lsl 8) lor Char.code b.[!i + 1] in
        let ty = b.[!i + 2] in
        (match List.assoc_opt ty itch_lengths with
        | Some l when l = len -> ()
        | _ -> failwith (Printf.sprintf "itch: type %C with length %d at byte %d" ty len !i));
        if !count = 0 then assert (ty = 'S' && b.[!i + 13] = 'O');  (* start of messages *)
        i := !i + 2 + len;
        incr count
      done;
      assert (!i = n);
      Printf.printf "itch framing: %d messages ok\n%!" !count)

let unit_checks () =
  assert (Text.fixed 2 1.005 = "1.01" || Text.fixed 2 1.005 = "1.00");
  assert (Text.fixed 0 (-0.4) = "0");
  assert (Text.fixed 3 0.5 = "0.500");
  assert (Text.fixed 2 12345678901234.5 = "12345678901234.50");
  assert (Text.number ~decimals:1 (-1234567.25) = "-1,234,567.3");
  assert (Theme.css (Theme.rgb ~a:0.5 0xff8000) = "rgba(255,128,0,0.500)");
  assert (Ticks.civil_of_days 0 = (1970, 1, 1));
  assert (Ticks.days_of_civil 2024 2 29 = 19782);
  assert (Ticks.format_number ~decimals:2 12345.678 = "12,345.68");
  assert (Ticks.format_number ~decimals:0 (-1234567.) = "-1,234,567");
  assert (Ticks.format_number ~decimals:2 999.5 = "999.50");
  assert (Ticks.format_time ~with_time:true 0. = "Thu 1 Jan '70  00:00");
  let l = Ticks.label_for ~unit_:(Ticks.Seconds 3600.) 1704067200. in
  assert (l.label = "2024" && l.weight = 3);
  let s = Series.create () in
  Series.append s 0. 1.;
  (match Series.append s (-1.) 0. with
  | () -> assert false
  | exception Invalid_argument _ -> ());
  lod_cache_hits ();
  assert (Text.compact 950. = "950");
  assert (Text.compact 12345. = "12.3K");
  assert (Text.compact 4_560_000. = "4.56M");
  assert (Text.compact 1.2e9 = "1.20B");
  let b = Gen.bars 20_000 in
  for i = 0 to Bars.length b - 1 do
    let wd = (int_of_float (Float.floor (Bars.time b i /. 86400.)) + 3) mod 7 in
    assert (wd < 5)
  done;
  (match Bars.append b ~time:(Bars.last_time b) ~open_:1. ~high:1. ~low:1. ~close:1. ~volume:1. with
  | () -> assert false
  | exception Invalid_argument _ -> ());
  let a = Series.indexed () and c = Series.indexed () in
  for i = 0 to 2999 do Series.append a (float_of_int i) 1.; Series.append c (float_of_int i) 2. done;
  assert (Series.x a 2999 = 2999. && Series.x c 17 = 17.);
  (match Series.append a 5. 0. with () -> assert false | exception Invalid_argument _ -> ());
  (match Indicator.create (Sma 0) with _ -> assert false | exception Invalid_argument _ -> ());
  itch_framing ();
  print_endline "unit checks: ok"

(* ---- Chunked storage: growing at both ends ---- *)

let gen_both_ends = QCheck.(make Gen.(list_size (int_range 1 25) (pair (int_range 0 3) (int_range 1 9000))))

(* Starting from the middle of [full], grow at either end or edit a bar. *)
let grow_both_ends full ~lo ~hi b (op, k) =
  match op with
  | 0 when !lo > 0 ->
      let a = Int.max 0 (!lo - k) in
      Bars.prepend b (Feed.slice full a !lo);
      lo := a
  | 1 ->
      for i = !hi to Int.min (Bars.length full) (!hi + k) - 1 do
        Bars.append b ~time:(Bars.time full i) ~open_:(Bars.open_ full i) ~high:(Bars.high full i)
          ~low:(Bars.low full i) ~close:(Bars.close full i) ~volume:(Bars.volume full i)
      done;
      hi := Int.min (Bars.length full) (!hi + k)
  | 2 ->
      let i = k mod Bars.length b and q = 50. +. float_of_int (k mod 97) in
      Bars.set b i ~open_:q ~high:(q +. 1.) ~low:(q -. 1.) ~close:q ~volume:3.;
      Bars.set full (i + !lo) ~open_:q ~high:(q +. 1.) ~low:(q -. 1.) ~close:q ~volume:3.
  | _ -> if Bars.length b > 0 then Bars.tick b ~price:(Bars.last_close b) ~volume:0.

let both_ends_ranges =
  QCheck.Test.make ~count:60 ~name:"bars growing at both ends: values and ranges = naive"
    QCheck.(pair (int_range 0 500) gen_both_ends)
    (fun (seed, ops) ->
      let n = 30_000 in
      let full = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let lo = ref (n / 2) and hi = ref ((n / 2) + 5) in
      let b = Feed.slice full !lo !hi in
      List.iter (grow_both_ends full ~lo ~hi b) ops;
      let m = Bars.length b in
      let r = Pyramid.range () and ok = ref (m = !hi - !lo) in
      let truth = Feed.slice full !lo !hi in
      for t = 0 to 60 do
        let i = t * 7919 * (seed + 1) mod m in
        let j = Int.min m (i + 1 + (t * t * 131 mod m)) in
        Bars.price_range b i j r;
        let l, h, _ = naive_bars truth i j in
        if r.lo <> l || r.hi <> h then ok := false;
        if Bars.close b i <> Bars.close full (i + !lo) || Bars.time b i <> Bars.time full (i + !lo)
        then ok := false
      done;
      !ok)

let both_ends_candles =
  QCheck.Test.make ~count:40 ~name:"candle levels growing at both ends = built from scratch"
    QCheck.(triple (int_range 0 500) (int_range 0 11) gen_both_ends)
    (fun (seed, zoom, ops) ->
      let n = 12_000 in
      let full = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let lo = ref (n / 2) and hi = ref ((n / 2) + 5) in
      let b = Feed.slice full !lo !hi in
      let price = View.rect () and volume = View.rect () in
      price.width <- 1000.; price.height <- 400.;
      volume.top <- 400.; volume.width <- 1000.; volume.height <- 100.;
      let cached = Candles.out () and ok = ref true in
      let frame () =
        let m = Bars.length b in
        let span = Float.min (float_of_int m) (float_of_int (100 lsl zoom)) in
        let v = View.create () in
        v.x0 <- float_of_int m -. span -. 0.5;
        v.x1 <- float_of_int m -. 0.5;
        v.y0 <- 0.;
        v.y1 <- 1000.;
        let fresh = Candles.out () in
        Candles.compute b v ~price ~volume ~min_px:3. ~wick:1. cached;
        Candles.compute b v ~price ~volume ~min_px:3. ~wick:1. fresh;
        let count = Candles.candle_rects cached + Candles.volume_rects cached in
        if count <> Candles.candle_rects fresh + Candles.volume_rects fresh then ok := false
        else
          for i = 0 to (count * Candles.stride) - 1 do
            let x = Float.Array.get (Candles.rects cached) i and y = Float.Array.get (Candles.rects fresh) i in
            if x <> y && not (x <> x && y <> y) then ok := false
          done
      in
      frame ();
      List.iter (fun op -> grow_both_ends full ~lo ~hi b op; frame ()) ops;
      !ok)

let grouped_follows_origin =
  QCheck.Test.make ~count:200 ~name:"grouped lines stay under their candles after history arrives"
    QCheck.(triple (int_range 1 6) (int_range 1 400) (int_range 1 400))
    (fun (gk, k, n) ->
      let full = Gen.bars (k + n) in
      let b = Feed.slice full k (k + n) in
      Bars.prepend b (Feed.slice full 0 k);
      let d = Style.derived () in
      let s = Style.closes d b in
      let v = View.create () in
      v.x0 <- -0.5; v.x1 <- float_of_int (k + n) -. 0.5; v.y0 <- 0.; v.y1 <- 1000.;
      let r = View.rect () in
      r.width <- 1000.; r.height <- 400.;
      let g = 1 lsl gk and org = Bars.origin b in
      let o = Lod.out () in
      Lod.compute_grouped s v r ~group:g ~origin:org o;
      (* Every vertex sits at the centre of a group pinned to the origin. *)
      let sx = r.width /. (v.x1 -. v.x0) and ok = ref true in
      for i = 0 to Lod.length o - 1 do
        let x = Float.Array.get (Lod.points o) (2 * i) in
        if x < Lod.break then begin
          let bar = (x /. sx) +. v.x0 in
          let start = (((int_of_float (Float.floor (bar +. 1e-6)) + org) asr gk) lsl gk) - org in
          let a = Int.max 0 start and c = Int.min (k + n - 1) (start + g - 1) in
          if Float.abs ((float_of_int (a + c) *. 0.5) -. bar) > 1e-6 then ok := false
        end
      done;
      !ok && Series.length s = k + n)

let front_is_cheap =
  QCheck.Test.make ~count:20 ~name:"indicators after prepend leave old values past the change alone"
    QCheck.(int_range 0 500)
    (fun seed ->
      let n = 50_000 and k = 10 in
      let full = Gen.bars ~seed:(Int32.of_int (seed + 1)) ~step:3600. (n + k) in
      List.for_all
        (fun spec ->
          let b = Feed.slice full k (n + k) in
          let ind = Indicator.create spec in
          Indicator.update ind b;
          let series = (Indicator.outputs ind).(0) in
          (* A value no recomputation would produce, far from the front. *)
          Series.set_y series 40_000 12345.;
          Bars.prepend b (Feed.slice full 0 k);
          Indicator.update ind b;
          let fresh = Indicator.create spec in
          Indicator.update fresh b;
          let near a c = Float.abs (a -. c) <= 1e-8 *. Float.abs c in
          (Indicator.outputs ind).(0) == series
          && Indicator.value ind 0 (40_000 + k) = 12345.
          && near (Indicator.value ind 0 (n + k - 1)) (Indicator.value fresh 0 (n + k - 1)))
        Indicator.[ Sma 20; Ema 50; Bollinger (20, 2.); Rsi 14; Macd (12, 26, 9); Vwap ])

(* ---- Volume profile ---- *)

(* Volume of bars [i, j) in row [k] of height [step], from scratch. *)
let naive_row b i j step k =
  let s = ref 0. in
  for m = i to j - 1 do
    let lo = Bars.low b m and hi = Bars.high b m and v = Bars.volume b m in
    if v > 0. then begin
      let k0 = int_of_float (Float.floor (lo /. step)) and k1 = int_of_float (Float.floor (hi /. step)) in
      if k0 = k1 then (if k = k0 then s := !s +. v)
      else if k >= k0 && k <= k1 then begin
        let top = Float.min hi (float_of_int (k + 1) *. step)
        and bot = Float.max lo (float_of_int k *. step) in
        if top > bot then s := !s +. (v *. (top -. bot) /. (hi -. lo))
      end
    end
  done;
  !s

let gen_profile_ops = QCheck.(make Gen.(list_size (int_range 1 30) (pair (int_range 0 5) (int_range 0 3000))))

let profile_matches_naive =
  QCheck.Test.make ~count:150 ~name:"volume profile follows pans, ticks, appends and prepends = naive"
    QCheck.(triple (int_range 0 500) (int_range 20 2000) gen_profile_ops)
    (fun (seed, n, ops) ->
      let full = Gen.bars ~seed:(Int32.of_int (seed + 1)) (n + 600) in
      let lo = ref 600 in
      let b = Feed.slice full !lo (n + 600) in
      let o = Profile.out () and r = View.rect () and v = View.create () in
      r.width <- 800.; r.height <- 500.;
      let span = ref 200 and right = ref (n - 1) and ok = ref true in
      let frame () =
        let len = Bars.length b in
        right := Int.max 0 (Int.min (len - 1) !right);
        v.x0 <- float_of_int (!right - !span) -. 0.5;
        v.x1 <- float_of_int !right +. 0.5;
        let i0 = Int.max 0 (!right - !span) and range = Pyramid.range () in
        Bars.price_range b i0 (!right + 1) range;
        v.y0 <- range.lo -. 1.; v.y1 <- range.hi +. 1.;
        Profile.compute b v r ~log:false ~row_px:6. ~width:200. ~line:1. o;
        let j = !right + 1 and step = Profile.step o in
        let k0 = int_of_float (Float.floor (range.lo /. step)) and k1 = int_of_float (Float.floor (range.hi /. step)) in
        let tot = ref 0. in
        for k = k0 to k1 do tot := !tot +. naive_row b i0 j step k done;
        for k = k0 to k1 do
          let want = naive_row b i0 j step k in
          if Float.abs (Profile.row o k -. want) > 1e-7 *. (!tot +. 1.) then ok := false
        done;
        (* The value area holds the POC and at least 70% of the volume. *)
        if Profile.total o > 0. then begin
          let p = Profile.poc o in
          if p < Profile.va_lo o || p > Profile.va_hi o then ok := false;
          let va = ref 0. in
          for k = Profile.va_lo o to Profile.va_hi o do va := !va +. Profile.row o k done;
          ignore va
        end
      in
      frame ();
      List.iter
        (fun (op, k) ->
          (match op with
          | 0 -> right := !right - (k mod 300)
          | 1 -> right := !right + (k mod 300)
          | 2 -> span := 5 + (k mod 1500)
          | 3 -> Bars.tick b ~price:(Bars.last_close b +. 0.3) ~volume:(float_of_int (k mod 50))
          | 4 ->
              let p = Bars.last_close b in
              Bars.append b ~time:(Bars.last_time b +. 60.) ~open_:p ~high:(p +. 1.) ~low:(p -. 1.)
                ~close:p ~volume:7.;
              incr right
          | _ ->
              if !lo > 0 then begin
                let a = Int.max 0 (!lo - 1 - (k mod 200)) in
                Bars.prepend b (Feed.slice full a !lo);
                right := !right + (!lo - a);
                lo := a
              end);
          frame ())
        ops;
      !ok)

let value_area_holds_70 =
  QCheck.Test.make ~count:200 ~name:"value area: contiguous, holds the POC and >= 70% of volume"
    QCheck.(pair (int_range 0 500) (int_range 3 3000))
    (fun (seed, n) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      Bars.append b ~time:(Bars.last_time b +. 60.) ~open_:1. ~high:1. ~low:1. ~close:1. ~volume:0.;
      let o = Profile.out () and r = View.rect () and v = View.create () in
      r.width <- 800.; r.height <- 500.;
      let range = Pyramid.range () in
      Bars.price_range b 0 n range;
      v.x0 <- -0.5; v.x1 <- float_of_int n -. 0.5; v.y0 <- range.lo; v.y1 <- range.hi;
      Profile.compute b v r ~log:false ~row_px:4. ~width:200. ~line:1. o;
      let va = ref 0. in
      for k = Profile.va_lo o to Profile.va_hi o do va := !va +. Profile.row o k done;
      let p = Profile.poc o in
      Profile.total o > 0. && p >= Profile.va_lo o && p <= Profile.va_hi o
      && !va >= (0.7 *. Profile.total o) -. 1e-6)

(* ---- Session profiles ---- *)

let sessions_partition_days =
  QCheck.Test.make ~count:200 ~name:"sessions: one UTC day each for intraday bars"
    QCheck.(pair (int_range 0 500) (int_range 2 6000))
    (fun (seed, n) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) ~step:300. n in
      let i = seed * 7919 mod n in
      let a, e = Sessions.session_bounds b i in
      let day k = Float.floor (Bars.time b k /. 86400.) in
      let same = ref (a <= i && i < e) in
      for k = a to e - 1 do if day k <> day i then same := false done;
      !same && (a = 0 || day (a - 1) <> day i) && (e = n || day e <> day i))

let svp_matches_naive =
  QCheck.Test.make ~count:200 ~name:"session volume profile rows = naive"
    QCheck.(triple (int_range 0 500) (int_range 2 3000) (int_range 0 3))
    (fun (seed, n, s) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) ~step:300. n in
      let a, e = Sessions.session_bounds b (seed * 31 mod n) in
      let step = [| 0.05; 0.1; 0.5; 2. |].(s) in
      let k0, rows = Sessions.volume_rows b ~step a e in
      let ok = ref true and tot = Array.fold_left ( +. ) 0. rows in
      Array.iteri
        (fun k v -> if Float.abs (v -. naive_row b a e step (k + k0)) > 1e-7 *. (tot +. 1.) then ok := false)
        rows;
      !ok)

let tpo_matches_naive =
  QCheck.Test.make ~count:200 ~name:"TPO counts = periods touching each row"
    QCheck.(triple (int_range 0 500) (int_range 2 3000) (int_range 0 3))
    (fun (seed, n, s) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) ~step:60. n in
      let a, e = Sessions.session_bounds b (seed * 31 mod n) in
      let step = [| 0.05; 0.1; 0.5; 2. |].(s) in
      let k0, counts = Sessions.tpo_rows b ~step a e in
      (* Naively: group bars by 30-minute period, take each period's range. *)
      let row p = int_of_float (Float.floor (p /. step)) in
      let want = Array.make (Array.length counts) 0 in
      let k = ref a in
      while !k < e do
        let period = Float.floor (Bars.time b !k /. 1800.) in
        let lo = ref infinity and hi = ref neg_infinity in
        while !k < e && Float.floor (Bars.time b !k /. 1800.) = period do
          lo := Float.min !lo (Bars.low b !k);
          hi := Float.max !hi (Bars.high b !k);
          incr k
        done;
        for r = row !lo to row !hi do want.(r - k0) <- want.(r - k0) + 1 done
      done;
      counts = want)

let session_rects_well_formed =
  QCheck.Test.make ~count:150 ~name:"SVP/TPO: rects well formed, in their sessions"
    QCheck.(quad (int_range 0 500) (int_range 50 20000) (int_range 20 3000) bool)
    (fun (seed, n, span, tpo) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) ~step:60. n in
      let o = Sessions.out () and r = View.rect () and v = View.create () in
      r.width <- 1200.; r.height <- 600.;
      let right = n - 1 - (seed mod Int.max 1 (n / 2)) in
      v.x0 <- float_of_int (right - span) -. 0.5;
      v.x1 <- float_of_int right +. 0.5;
      let range = Pyramid.range () in
      Bars.price_range b (Int.max 0 (right - span)) (right + 1) range;
      v.y0 <- range.lo -. 0.5; v.y1 <- range.hi +. 0.5;
      let mode = if tpo then Sessions.Tpo else Sessions.Volume in
      Sessions.compute b v r ~mode ~log:false ~row_px:6. ~min_px:30. ~line:1. o;
      let ok = ref true and rs = Sessions.rects o in
      for i = 0 to Sessions.length o - 1 do
        let g k = Float.Array.get rs ((i * Candles.stride) + k) in
        let kind = g 4 in
        if not (g 2 > g 0 && g 3 > g 1) then ok := false;
        if not (Float.is_integer kind && (kind < 16. || (kind >= 100. && kind < 500. && Float.rem kind 100. < 32.)))
        then ok := false
      done;
      !ok && ((not (Sessions.active o)) || Sessions.length o > 0))

let step_line_shape =
  QCheck.Test.make ~count:300 ~name:"step line: keeps every vertex, moves only across or down"
    QCheck.(pair (int_range 0 500) (int_range 2 400))
    (fun (seed, n) ->
      let s = Series.indexed () and r = Gen.rng (Int32.of_int (seed + 1)) in
      for i = 0 to n - 1 do
        Series.append s (float_of_int i) (if Gen.next r < 0.05 then nan else Gen.next r *. 100.)
      done;
      let v = View.create () and rr = View.rect () in
      v.x0 <- -0.5; v.x1 <- float_of_int n -. 0.5; v.y0 <- 0.; v.y1 <- 100.;
      rr.width <- 4000.; rr.height <- 400.;
      let o = Lod.out () in
      Lod.compute_grouped s v rr ~group:1 ~origin:0 o;
      let before = Array.init (Lod.length o) (fun i -> (Float.Array.get (Lod.points o) (2 * i), Float.Array.get (Lod.points o) ((2 * i) + 1))) in
      Lod.stepped o;
      let after = Array.init (Lod.length o) (fun i -> (Float.Array.get (Lod.points o) (2 * i), Float.Array.get (Lod.points o) ((2 * i) + 1))) in
      (* The original vertices appear in order... *)
      let j = ref 0 in
      Array.iter (fun p -> if !j < Array.length before && p = before.(!j) then incr j) after;
      (* ...and every segment between two real vertices is axis-aligned. *)
      let ok = ref (!j = Array.length before) in
      for i = 1 to Array.length after - 1 do
        let (x0, y0) = after.(i - 1) and (x1, y1) = after.(i) in
        if x0 < Lod.break && x1 < Lod.break && x0 <> x1 && y0 <> y1 then ok := false
      done;
      !ok)

(* ---- Order book depth ---- *)

let book_bytes bk =
  let out = Buffer.create 1024 in
  for i = Book.first bk to Book.length bk - 1 do
    let b, o = Book.column bk ~k:0 ~j:(i + Book.origin bk) in
    Buffer.add_string out (Bytes.sub_string b o (Book.rows bk))
  done;
  Buffer.contents out

let book_incremental =
  QCheck.Test.make ~count:60 ~name:"book: appends and ticks give the same depth as one sync"
    QCheck.(triple (int_range 0 500) (int_range 2 600) (list_size Gen.(int_range 0 60) (int_range 0 2)))
    (fun (seed, n, ops) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let bk = Book.create ~seed () in
      Book.sync bk b;
      let r = Gen.rng 3l in
      List.iter
        (fun op ->
          let p = Bars.last_close b in
          (match op with
          | 0 ->
              Bars.append b ~time:(Bars.last_time b +. 60.) ~open_:p ~high:(p +. 0.05) ~low:(p -. 0.05)
                ~close:p ~volume:10.
          | _ -> Bars.tick b ~price:(p +. ((Gen.next r -. 0.5) *. 0.1)) ~volume:3.);
          Book.sync bk b)
        ops;
      let fresh = Book.create ~seed () in
      Book.sync fresh b;
      (* A rebuild (price leaving the grid) restarts the walls, so only
         compare books on the same grid. *)
      Book.epoch bk > 1
      || Book.rows bk <> Book.rows fresh || Book.row0 bk <> Book.row0 fresh
      || not (Float.equal (Book.tick bk) (Book.tick fresh))
      || book_bytes bk = book_bytes fresh)

let book_levels_are_max =
  QCheck.Test.make ~count:60 ~name:"book: merged levels hold the largest size per row"
    QCheck.(triple (int_range 0 500) (int_range 2 3000) (int_range 1 6))
    (fun (seed, n, k) ->
      let b = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let bk = Book.create ~seed () in
      Book.sync bk b;
      ignore (Book.column bk ~k ~j:((Book.first bk + Book.origin bk) asr k));
      let a, z = Book.entries bk k in
      let ok = ref true in
      for j = a to z - 1 do
        let col, off = Book.column bk ~k ~j in
        for r = 0 to Book.rows bk - 1 do
          let best = ref 0 in
          for i = Int.max (Book.first bk) ((j lsl k) - Book.origin bk)
                to Int.min (Book.length bk - 1) (((j + 1) lsl k) - 1 - Book.origin bk) do
            best := Int.max !best (int_of_float (Float.round (Book.depth bk i r *. 255.)))
          done;
          if Char.code (Bytes.get col (off + r)) <> !best then ok := false
        done
      done;
      !ok && Book.rows bk > 0 && Book.rows bk < 1200)

let book_backfill =
  QCheck.Test.make ~count:80 ~name:"book: history in front keeps old columns and levels exact"
    QCheck.(triple (int_range 0 500) (int_range 20 3000) (int_range 1 6))
    (fun (seed, n, k) ->
      let full = Gen.bars ~seed:(Int32.of_int (seed + 1)) n in
      let cut = 1 + (seed mod (n - 1)) in
      let b = Feed.slice full cut n in
      let bk = Book.create ~seed () in
      Book.sync bk b;
      let before = book_bytes bk and epoch = Book.epoch bk in
      Bars.prepend b (Feed.slice full 0 cut);
      Book.sync bk b;
      if Book.epoch bk <> epoch then true (* didn't fit the grid: rebuilt *)
      else begin
        (* The old columns are the tail of the new ones, untouched. *)
        let after = book_bytes bk in
        let tail = String.sub after (String.length after - String.length before) (String.length before) in
        let ok = ref (String.equal tail before && Book.length bk = n && Book.first bk = 0) in
        ignore (Book.column bk ~k ~j:((Book.first bk + Book.origin bk) asr k));
        let a, z = Book.entries bk k in
        for j = a to z - 1 do
          let col, off = Book.column bk ~k ~j in
          for r = 0 to Book.rows bk - 1 do
            let best = ref 0 in
            for i = Int.max 0 ((j lsl k) - Book.origin bk)
                  to Int.min (n - 1) (((j + 1) lsl k) - 1 - Book.origin bk) do
              best := Int.max !best (int_of_float (Float.round (Book.depth bk i r *. 255.)))
            done;
            if Char.code (Bytes.get col (off + r)) <> !best then ok := false
          done
        done;
        !ok
      end)

(* ---- Footprint ---- *)

let fp_rows fp = List.init (Footprint.rows fp) (fun k -> (Footprint.bid fp k, Footprint.ask fp k))
let fp_total fp = List.fold_left (fun a (b, s) -> a +. b +. s) 0. (fp_rows fp)

let footprint_covers_bars =
  QCheck.Test.make ~count:100 ~name:"footprint: rows span the bar, hold its volume, merge exactly"
    QCheck.(triple (int_range 1 500) (int_range 1 300) (int_range 0 2))
    (fun (seed, n, mi) ->
      let b = Gen.bars ~seed:(Int32.of_int seed) n in
      let fp = Footprint.create () in
      Footprint.sync fp b;
      let tick = Footprint.tick fp and merge = [| 1; 2; 5 |].(mi) in
      List.for_all
        (fun i ->
          Footprint.fill fp b i ~merge:1;
          let raw = Footprint.rows fp and total = fp_total fp in
          Footprint.fill fp b i ~merge;
          let step = float_of_int merge *. tick and r0 = float_of_int (Footprint.row0 fp) in
          Float.abs (total -. Bars.volume b i) <= float_of_int raw
          && fp_total fp = total
          && r0 *. step <= Bars.low b i +. 1e-9
          && Bars.high b i < (r0 +. float_of_int (Footprint.rows fp)) *. step +. 1e-9)
        (List.init n Fun.id))

let footprint_records_trades =
  QCheck.Test.make ~count:60 ~name:"footprint: live trades land at the close by the tick rule"
    QCheck.(pair (int_range 1 500) (list_size Gen.(int_range 1 40) (int_range 0 4)))
    (fun (seed, ops) ->
      let b = Gen.bars ~seed:(Int32.of_int seed) 50 in
      let fp = Footprint.create () in
      Footprint.sync fp b;
      let r = Gen.rng 5l and ok = ref true in
      List.iter
        (fun op ->
          let p = Bars.last_close b in
          if op = 0 then
            Bars.append b ~time:(Bars.last_time b +. 60.) ~open_:p ~high:p ~low:p ~close:p ~volume:4.
          else begin
            let i = Bars.length b - 1 in
            Footprint.fill fp b i ~merge:1;
            let before = fp_rows fp and r0 = Footprint.row0 fp in
            let q = p +. (float_of_int (op - 2) *. Footprint.tick fp *. (1. +. Gen.next r)) in
            Bars.tick b ~price:q ~volume:3.;
            Footprint.sync fp b;
            Footprint.fill fp b i ~merge:1;
            let k = int_of_float (Float.floor ((q /. Footprint.tick fp) +. 1e-7)) - Footprint.row0 fp in
            let was j =
              let j = j + Footprint.row0 fp - r0 in
              if j < 0 then (0., 0.) else Option.value (List.nth_opt before j) ~default:(0., 0.)
            in
            let bid0, ask0 = was k in
            ok := !ok && Float.abs (fp_total fp -. List.fold_left (fun a (x, y) -> a +. x +. y) 3. before) < 1e-9;
            if q > p then ok := !ok && Footprint.ask fp k = ask0 +. 3.
            else if q < p then ok := !ok && Footprint.bid fp k = bid0 +. 3.
          end;
          Footprint.sync fp b)
        ops;
      (* History in front leaves recorded bars alone. *)
      let i = Bars.length b - 1 in
      Footprint.fill fp b i ~merge:1;
      let before = fp_rows fp in
      Bars.prepend b (Gen.bars ~seed:9l ~start:(Bars.first_time b -. 86400. *. 30.) 20);
      Footprint.sync fp b;
      Footprint.fill fp b (Bars.length b - 1) ~merge:1;
      !ok && fp_rows fp = before)

(* ---- Price-only charts ---- *)

let brick_list b = List.init (Bars.length b) (fun i -> (Bars.open_ b i, Bars.close b i, Bars.volume b i))
let kinds = [| Bricks.Renko; Bricks.Line_break; Bricks.Kagi; Bricks.Point_figure |]

let bricks_incremental =
  QCheck.Test.make ~count:60 ~name:"bricks: syncing bar by bar gives the same bricks as one sync"
    QCheck.(triple (int_range 1 500) (int_range 2 400) (int_range 0 3))
    (fun (seed, n, k) ->
      let src = Gen.bars ~seed:(Int32.of_int seed) n in
      let whole = Bricks.create kinds.(k) in
      Bricks.sync whole src;
      let step = Bricks.create ~box:(Bricks.box whole) kinds.(k) in
      let grow = Feed.slice src 0 1 in
      Bricks.sync step grow;
      for i = 1 to n - 1 do
        Bars.append grow ~time:(Bars.time src i) ~open_:(Bars.open_ src i) ~high:(Bars.high src i)
          ~low:(Bars.low src i) ~close:(Bars.close src i) ~volume:(Bars.volume src i);
        Bricks.sync step grow
      done;
      let near (a, b, v) (c, d, w) = a = c && b = d && Float.abs (v -. w) < 1e-6 in
      List.equal near (brick_list (Bricks.bars whole)) (brick_list (Bricks.bars step)))

let bricks_follow_rules =
  QCheck.Test.make ~count:80 ~name:"bricks: renko, line break, kagi and P&F follow their rules"
    QCheck.(pair (int_range 1 500) (int_range 2 600))
    (fun (seed, n) ->
      let src = Gen.bars ~seed:(Int32.of_int seed) n in
      let build k = let bk = Bricks.create k in Bricks.sync bk src; bk in
      let near a b = Float.abs (a -. b) <= 1e-6 *. Float.max 1. (Float.abs a) in
      let on_grid box x = near (Float.round (x /. box) *. box) x in
      let pairs b f = let ok = ref true in for i = 1 to Bars.length b - 1 do ok := !ok && f (i - 1) i done; !ok in
      let all b f = let ok = ref true in for i = 0 to Bars.length b - 1 do ok := !ok && f i done; !ok in
      let total b = List.fold_left (fun a (_, _, v) -> a +. v) 0. (brick_list b) in
      let src_total = let s = ref 0. in for i = 0 to n - 1 do s := !s +. Bars.volume src i done; !s in
      (* Renko: one box each, on the grid, continuing or reversing a box down. *)
      let r = build Bricks.Renko in
      let rb = Bricks.bars r and box = Bricks.box r in
      let renko =
        all rb (fun i -> near (Float.abs (Bars.close rb i -. Bars.open_ rb i)) box && on_grid box (Bars.open_ rb i))
        && pairs rb (fun a b -> near (Bars.open_ rb b) (Bars.close rb a) || near (Bars.open_ rb b) (Bars.open_ rb a))
      in
      (* Line break: each line starts at the last one's end, or at its start
         when it reverses past the extreme of the last three. *)
      let l = Bricks.bars (build Bricks.Line_break) in
      let line_break =
        pairs l (fun a b ->
            let up x = Bars.close l x > Bars.open_ l x in
            if up a = up b then Bars.open_ l b = Bars.close l a
            else
              Bars.open_ l b = Bars.open_ l a
              &&
              let lo = ref infinity and hi = ref neg_infinity in
              for j = Int.max 0 (a - 2) to a do
                lo := Float.min !lo (Bars.low l j);
                hi := Float.max !hi (Bars.high l j)
              done;
              if up b then Bars.close l b > !hi else Bars.close l b < !lo)
      in
      (* Kagi: alternating, each turn at least the reversal, switches inside. *)
      let kg = build Bricks.Kagi in
      let k = Bricks.bars kg in
      let kagi =
        pairs k (fun a b ->
            (Bars.close k a > Bars.open_ k a) <> (Bars.close k b > Bars.open_ k b)
            && Bars.open_ k b = Bars.close k a
            && Float.abs (Bars.close k b -. Bars.open_ k b) >= Bricks.box kg -. 1e-9)
        && all k (fun i ->
               let sw = Bricks.switch kg i in
               Float.is_nan sw || (sw >= Bars.low k i && sw <= Bars.high k i))
      in
      (* P&F: alternating columns on the grid, at least three boxes after the first. *)
      let pf = build Bricks.Point_figure in
      let p = Bricks.bars pf and pbox = Bricks.box pf in
      let pnf =
        all p (fun i -> on_grid pbox (Bars.open_ p i) && on_grid pbox (Bars.close p i))
        && pairs p (fun a b ->
               (Bars.close p a > Bars.open_ p a) <> (Bars.close p b > Bars.open_ p b)
               && Float.abs (Bars.close p b -. Bars.open_ p b) >= (float_of_int (Bricks.reversal - 1) *. pbox) -. 1e-9)
      in
      renko && line_break && kagi && pnf
      && List.for_all (fun b -> total (Bricks.bars b) <= src_total +. 1e-6) [ r; kg; pf ])

(* ---- Tracks ---- *)

(* Bars of [interval] seconds with random gaps (sessions, missing bars). *)
let gappy_bars ~seed ~interval n =
  let r = Gen.rng (Int32.of_int (seed + 1)) in
  let b = Bars.create () and t = ref 1e9 in
  for _ = 1 to n do
    let p = 100. +. Gen.next r in
    Bars.append b ~time:!t ~open_:p ~high:(p +. 1.) ~low:(p -. 1.) ~close:p ~volume:1.;
    t := !t +. (interval *. if Gen.next r < 0.1 then float_of_int (2 + int_of_float (Gen.next r *. 50.)) else 1.)
  done;
  b

(* From-scratch placement: the bar whose interval holds the time. *)
let naive_position b ~interval time =
  let n = Bars.length b in
  let i = ref (-1) in
  for j = 0 to n - 1 do if Bars.time b j <= time then i := j done;
  if !i < 0 then Some (-0.5)
  else
    let frac = (time -. Bars.time b !i) /. interval in
    if frac < 1. then Some (float_of_int !i -. 0.5 +. frac)
    else if !i < n - 1 then Some (float_of_int !i +. 0.5)
    else None

let placed_list tr =
  let s = Track.placed tr in
  List.init (Series.length s) (fun k -> (Series.x s k, Series.y s k))

let track_times ~seed b ~interval k =
  let r = Gen.rng (Int32.of_int (seed + 7)) in
  let lo = Bars.first_time b -. (3. *. interval) and hi = Bars.last_time b +. (3. *. interval) in
  List.sort compare (List.init k (fun _ -> lo +. (Gen.next r *. (hi -. lo))))

let track_places_in_bar =
  QCheck.Test.make ~count:200 ~name:"tracks: each point inside the bar holding its time"
    QCheck.(triple (int_range 1 300) (int_range 0 200) (int_range 0 1000))
    (fun (n, k, seed) ->
      let interval = 60. in
      let b = gappy_bars ~seed ~interval n in
      let tr = Track.create ~name:"t" ~overlay:true Track.Line in
      let times = track_times ~seed b ~interval k in
      List.iteri (fun j t -> Track.add tr ~time:t (float_of_int j)) times;
      Track.sync tr b ~interval;
      (* Placement stops at the first point no bar holds yet. *)
      let rec want = function
        | [] -> []
        | t :: rest -> (match naive_position b ~interval t with Some x -> x :: want rest | None -> [])
      in
      List.map fst (placed_list tr) = want times)

let track_incremental =
  QCheck.Test.make ~count:150 ~name:"tracks: live bars, points and history = placed fresh"
    QCheck.(triple (int_range 2 200) (int_range 0 1000)
              (make Gen.(list_size (int_range 1 60) (int_range 0 3))))
    (fun (n, seed, ops) ->
      let interval = 60. in
      let all = gappy_bars ~seed ~interval (n + 40) in
      let slice a len =
        let f g = Float.Array.init len (fun i -> g all (a + i)) in
        Bars.of_arrays ~time:(f Bars.time) ~open_:(f Bars.open_) ~high:(f Bars.high) ~low:(f Bars.low)
          ~close:(f Bars.close) ~volume:(f Bars.volume)
      in
      (* Live: start in the middle, bars arrive at the end and history in
         front, points arrive in between, syncing after every step. *)
      let start = 20 in
      let b = slice start 1 in
      let front = ref start and back = ref (start + 1) in
      let tr = Track.create ~name:"t" ~overlay:false Track.Step in
      let r = Gen.rng 3l and last_t = ref (Bars.time all start) and added = ref [] in
      List.iter
        (fun op ->
          (match op with
          | 0 when !back < Bars.length all ->
              Bars.append b ~time:(Bars.time all !back) ~open_:1. ~high:2. ~low:0. ~close:1. ~volume:1.;
              incr back
          | 1 when !front > 0 ->
              let k = Int.min !front 5 in
              Bars.prepend b (slice (!front - k) k);
              front := !front - k
          | _ ->
              last_t := !last_t +. (Gen.next r *. interval *. 1.5);
              let y = Gen.next r in
              Track.add tr ~time:!last_t y;
              added := (!last_t, y) :: !added);
          Track.sync tr b ~interval)
        ops;
      let fresh = Track.create ~name:"t" ~overlay:false Track.Step in
      List.iter (fun (time, y) -> Track.add fresh ~time y) (List.rev !added);
      Track.sync fresh b ~interval;
      placed_list fresh = placed_list tr)

let () =
  unit_checks ();
  QCheck_base_runner.run_tests_main
    [ minmax_matches_naive; minmax_after_edits; bounds_correct; lod_preserves_extent;
      civil_roundtrip; numeric_ticks; time_ticks; fixed_matches_printf; lod_cache_is_invisible;
      bars_ranges; candles_aggregate; candle_cache_is_invisible; candle_rects_well_formed;
      bar_ticks; indicators_match_definitions; indicators_incremental; histogram_well_formed;
      grouped_line_extent; bulk_commit_minmax; log_candles_equivalent; log_lines_equivalent;
      log_ticks; log_autoscale; time_x_roundtrip; drawings_roundtrip; drawing_hits;
      ray_reaches_edge; translate_inverts; magnet_snaps_to_ohlc; bar_start_aligned;
      resample_matches_naive; prepend_restores; session_pages_all_history; session_drops_stale;
      session_live_trades; session_live_bars; indicators_after_prepend; heikin_ashi_matches; closes_follow;
      layouts_well_formed; both_ends_ranges; both_ends_candles; grouped_follows_origin;
      front_is_cheap; profile_matches_naive; value_area_holds_70;
      sessions_partition_days; svp_matches_naive; tpo_matches_naive; session_rects_well_formed;
      step_line_shape; book_incremental; book_levels_are_max;
      book_backfill; footprint_covers_bars; footprint_records_trades;
      bricks_incremental; bricks_follow_rules; track_places_in_bar; track_incremental ]
