(* Headless chart state: the data, the view onto it and the plot rectangles.
   Everything here is independent of the browser so it can be driven by a
   renderer, a test, a benchmark or an exporter alike.

   Line data is positioned by time. Bars are positioned by index (bar i at
   x = i), like TradingView, so session gaps take no space; their times only
   label the axis. Everything below works in "x", which is one or the other. *)

type data = Line of Series.t | Bars of Bars.t

(* Price scale modes, as on TradingView. Only [Log] changes the geometry:
   the view's y range is then in log units. [Percent] and [Indexed] are
   linear in price and only relabel it against the first visible value. *)
type scale = Linear | Log | Percent | Indexed

type t = {
  mutable data : data;
  mutable scale : scale;
  mutable zone : Cal.Zone.t;
  view : View.t;
  plot : View.rect;  (* price pane, renderer pixels *)
  volume : View.rect;  (* volume pane; zero height for lines *)
  mutable autoscale : bool;
  mutable margin_top : float;  (* fraction of plot height *)
  mutable margin_bottom : float;
  mutable right_offset : float;  (* blank fraction right of the latest point *)
  lod : Lod.out;
  candles : Candles.out;
  mm : Series.range;
}

let create_data data =
  {
    data;
    scale = Linear;
    zone = Cal.Zone.utc;
    view = View.create ();
    plot = View.rect ();
    volume = View.rect ();
    autoscale = true;
    margin_top = 0.12;
    margin_bottom = 0.08;
    right_offset = 0.04;
    lod = Lod.out ();
    candles = Candles.out ();
    mm = Series.range ();
  }

let create ?(series = Series.create ()) () = create_data (Line series)
let data m = m.data

let length m = match m.data with Line s -> Series.length s | Bars b -> Bars.length b
let has_data m = length m > 0

(* Data extent in x. *)
let first_x m = match m.data with Line s -> Series.first_x s | Bars _ -> 0.

let last_x m =
  match m.data with Line s -> Series.last_x s | Bars b -> float_of_int (Bars.length b - 1)

let data_span m = if length m < 2 then 1. else last_x m -. first_x m

(* Narrowest view: a handful of points. Widest: all data with room around. *)
let min_span m =
  match m.data with
  | Line _ ->
      let n = length m in
      if n < 2 then 1. else Float.max 1e-9 (data_span m /. float_of_int (n - 1) *. 6.)
  | Bars _ -> 8.

let max_span m =
  match m.data with Line _ -> data_span m *. 1.6 | Bars _ -> Float.max 50. (data_span m *. 1.6)

(* Visible index range [i0, i1), widened to the nearest point when empty so
   the scale stays put. An unboxed tuple, so returning it doesn't allocate. *)
let visible_range m : #(int * int) =
  let v = m.view and n = length m in
  let #(i0, i1) =
    match m.data with
    | Line s ->
        let i0 = Series.lower_bound s (Float_u.of_float v.x0) 0 n in
        #(i0, Series.upper_bound s (Float_u.of_float v.x1) i0 n)
    | Bars _ ->
        #(Int.max 0 (int_of_float (Float.ceil (v.x0 -. 0.5))),
          Int.min n (int_of_float (Float.floor (v.x1 +. 0.5)) + 1))
  in
  if i1 > i0 then #(i0, i1)
  else
    let i = Int.max 0 (Int.min (n - 1) i0) in
    #(i, i + 1)

let autoscale_y ?(data = true) ?(lo = infinity) ?(hi = neg_infinity) m =
  if has_data m then begin
    let #(i0, i1) = visible_range m in
    if data then
      (match m.data with
      | Line s -> Series.minmax s i0 i1 m.mm
      | Bars b -> Bars.price_range b i0 i1 m.mm)
    else begin
      m.mm.lo <- infinity;
      m.mm.hi <- neg_infinity
    end;
    if lo < m.mm.lo then m.mm.lo <- lo;
    if hi > m.mm.hi then m.mm.hi <- hi;
    let log = match m.scale with Log -> true | Linear | Percent | Indexed -> false in
    (* On a log scale, fit the positive part (prices <= 0 can't be shown). *)
    if log && m.mm.hi > 0. && not (m.mm.lo > 0.) then m.mm.lo <- m.mm.hi *. 1e-3;
    if m.mm.lo <= m.mm.hi && ((not log) || m.mm.lo > 0.) then begin
      let v = m.view in
      let lo = if log then Stdlib.log m.mm.lo else m.mm.lo
      and hi = if log then Stdlib.log m.mm.hi else m.mm.hi in
      let lo, hi =
        if hi -. lo > 1e-12 *. Float.abs hi then (lo, hi)
        else
          let d = if log then 0.01 else Float.max 1e-9 (Float.abs hi *. 0.01) in
          (lo -. d, hi +. d)
      in
      let inner = 1. -. m.margin_top -. m.margin_bottom in
      let span = (hi -. lo) /. inner in
      v.y0 <- lo -. (span *. m.margin_bottom);
      v.y1 <- hi +. (span *. m.margin_top)
    end
  end

(* Show x in [x0, x1] plus the right offset, autoscale on. *)
let show m x0 x1 =
  let span = Float.max (x1 -. x0) (min_span m) in
  m.view.x0 <- x0;
  m.view.x1 <- x0 +. (span /. (1. -. m.right_offset));
  m.autoscale <- true;
  autoscale_y m

let fit m =
  if has_data m then
    match m.data with
    | Line _ -> show m (first_x m) (last_x m)
    | Bars _ -> show m (-0.5) (last_x m +. 0.5)

let show_last m count =
  if has_data m then
    match m.data with
    | Line _ -> fit m
    | Bars _ -> show m (Float.max (-0.5) (last_x m +. 0.5 -. float_of_int count)) (last_x m +. 0.5)

let clamp_x m =
  if has_data m then begin
    let v = m.view in
    let span = View.span_x v in
    let lo = first_x m and hi = last_x m in
    let keep = span *. 0.15 in
    if v.x0 > hi -. keep then View.pan_x v (hi -. keep -. v.x0);
    if v.x1 < lo +. keep then View.pan_x v (lo +. keep -. v.x1)
  end

let pan_px m dx_px =
  let v = m.view in
  View.pan_x v (-.dx_px *. View.span_x v /. m.plot.width);
  clamp_x m

let pan_y_px m dy_px =
  let v = m.view in
  View.pan_y v (dy_px *. View.span_y v /. m.plot.height)

let zoom_x_at m ~px ~factor =
  let v = m.view in
  let span = View.span_x v in
  let target = Float.min (max_span m) (Float.max (min_span m) (span *. factor)) in
  let anchor = View.x_of_px v m.plot px in
  View.zoom_x v ~anchor ~factor:(target /. span);
  clamp_x m

let zoom_y_at m ~py ~factor =
  m.autoscale <- false;
  let v = m.view in
  let anchor = View.y_of_px v m.plot py in
  View.zoom_y v ~anchor ~factor

(* Is the latest point on screen? If so, live updates keep it there. *)
let following m =
  has_data m
  &&
  let last = last_x m in
  last <= m.view.x1 && last >= m.view.x0

(* Scroll with the data when the previous last point was on screen. *)
let follow_from m ~prev_last_x =
  if has_data m then begin
    let last = last_x m in
    if last > prev_last_x && prev_last_x <= m.view.x1 && prev_last_x >= m.view.x0 then
      View.pan_x m.view (last -. prev_last_x)
  end

let series m =
  match m.data with Line s -> s | Bars _ -> invalid_arg "Model.series: the model holds bars"

let bars m =
  match m.data with Bars b -> b | Line _ -> invalid_arg "Model.bars: the model holds a line"

let append m x y =
  let s = series m in
  let follow = following m in
  let prev = if has_data m then Series.last_x s else x in
  Series.append s x y;
  if follow then View.pan_x m.view (x -. prev)

let set_last m y = Series.set_last (series m) y

let append_bar m ~time ~open_ ~high ~low ~close ~volume =
  let b = bars m in
  let follow = following m in
  Bars.append b ~time ~open_ ~high ~low ~close ~volume;
  if follow && Bars.length b > 1 then View.pan_x m.view 1.

let tick m ~price ~volume = Bars.tick (bars m) ~price ~volume

(* History loaded on the left: bar indices shift by the bars added, so
   shift the view with them to keep the same bars on screen. *)
let prepend_bars m older =
  let k = Bars.length older in
  Bars.prepend (bars m) older;
  View.pan_x m.view (float_of_int k)

let set_data m d =
  m.data <- d;
  fit m

let set_series m s = set_data m (Line s)

(* Pick the point under data x: nearest in time for lines, the bar whose
   slot contains x for bars. -1 when empty. *)
let nearest m x =
  match m.data with
  | Line s -> Series.nearest s x
  | Bars b ->
      let n = Bars.length b in
      if n = 0 then -1 else Int.max 0 (Int.min (n - 1) (int_of_float (Float.round x)))

let x_at m i = match m.data with Line s -> Series.x s i | Bars _ -> float_of_int i
let time_at m i = match m.data with Line s -> Series.x s i | Bars b -> Bars.time b i
let value_at m i = match m.data with Line s -> Series.y s i | Bars b -> Bars.close b i

let last_value m =
  match m.data with Line s -> Series.last_y s | Bars b -> Bars.last_close b

(* Typical seconds between points, for deciding whether labels need a time. *)
let interval m =
  let n = length m in
  if n < 2 then 0.
  else
    match m.data with
    | Line _ -> data_span m /. float_of_int (n - 1)
    | Bars b -> Bars.time b (n - 1) -. Bars.time b (n - 2)

(* Bars half a day apart or less. Take the smallest of the last few gaps: the
   last one alone may be a weekend. *)
let intraday m =
  match m.data with
  | Line _ -> interval m < 86400.
  | Bars b ->
      let n = Bars.length b in
      let rec go i = i > 0 && i > n - 9 && (Bars.time b i -. Bars.time b (i - 1) <= 43200. || go (i - 1)) in
      n < 2 || go (n - 1)

let time_zone m = m.zone
let set_time_zone m zone = m.zone <- zone

(* A daily bar stands for a date, which a time zone must not move. *)
let label_zone m = if intraday m then m.zone else Cal.Zone.utc
let to_local zone t = Float_u.to_float (Cal.Zone.to_local zone (Float_u.of_float t))
let of_local zone t = Float_u.to_float (Cal.Zone.boundary zone (Float_u.of_float t))
let time_label m i = Ticks.format_time ~with_time:(intraday m) (to_local (label_zone m) (time_at m i))

(* [Ticks] only knows UTC, so it sees local times read as UTC. *)
let x_ticks m ~px_per_x ~min_px =
  let v = m.view and zone = label_zone m in
  match m.data with
  | Line _ ->
      let ticks = Ticks.time ~x0:(to_local zone v.x0) ~x1:(to_local zone v.x1) ~px_per_sec:px_per_x ~min_px in
      (* Clocks that go forward skip an hour, and no tick may name it. *)
      Array.to_list ticks
      |> List.filter_map (fun (k : Ticks.time_tick) ->
             if Cal.Zone.is_skipped zone (Float_u.of_float k.t) then None else Some { k with t = of_local zone k.t })
      |> Array.of_list
  | Bars b ->
      let n = Bars.length b in
      let i0 = Int.max 0 (int_of_float (Float.ceil v.x0)) in
      let i1 = Int.min (n - 1) (int_of_float (Float.floor v.x1)) in
      Ticks.bars ~i0 ~i1 ~time:(fun i -> to_local zone (Bars.time b i))
        ~index_at:(fun t -> Bars.index_at_or_after b (of_local zone t)) ~px_per_bar:px_per_x ~min_px

(* Prepare geometry for drawing: autoscale (if enabled) then LOD. The
   optional arguments are filled in by [update]; this is the checked part. *)
let[@zero_alloc] update_with ~min_bar_px ~wick m =
  if m.autoscale then autoscale_y m;
  match m.data with
  | Line s -> Lod.compute s m.view m.plot m.lod
  | Bars b ->
      Candles.compute b m.view ~price:m.plot ~volume:m.volume ~min_px:min_bar_px ~wick m.candles

let update ?(min_bar_px = 3.) ?(wick = 1.) m = update_with ~min_bar_px ~wick m

let view m = m.view
let plot m = m.plot
let volume_plot m = m.volume
let lod m = m.lod
let candles m = m.candles
let autoscale m = m.autoscale
let set_autoscale m b = m.autoscale <- b

let visible m = let #(i0, i1) = visible_range m in (i0, i1)

(* ---- Time <-> x ----

   Drawings are anchored in time, not bar index, so they survive history
   being loaded on the left and can reach into the future. For bars, a time
   between two bars maps proportionally between them, and times outside the
   data extrapolate at the typical bar interval. *)

let interval_or_1 m = let i = interval m in if i > 0. then i else 1.

let x_of_time m t =
  match m.data with
  | Line _ -> t
  | Bars b ->
      let n = Bars.length b in
      if n = 0 then 0.
      else begin
        let i = Bars.index_at_or_after b t in
        if i = 0 then (t -. Bars.time b 0) /. interval_or_1 m
        else if i = n then float_of_int (n - 1) +. ((t -. Bars.time b (n - 1)) /. interval_or_1 m)
        else
          let t0 = Bars.time b (i - 1) and t1 = Bars.time b i in
          float_of_int (i - 1) +. ((t -. t0) /. (t1 -. t0))
      end

let time_of_x m x =
  match m.data with
  | Line _ -> x
  | Bars b ->
      let n = Bars.length b in
      if n = 0 then 0.
      else if x <= 0. then Bars.time b 0 +. (x *. interval_or_1 m)
      else if x >= float_of_int (n - 1) then
        Bars.time b (n - 1) +. ((x -. float_of_int (n - 1)) *. interval_or_1 m)
      else
        let i = int_of_float (Float.floor x) in
        let t0 = Bars.time b i and t1 = Bars.time b (i + 1) in
        t0 +. ((x -. float_of_int i) *. (t1 -. t0))

(* The time of the bar slot under x (bars), or x itself (lines). *)
let snap_time m x =
  match m.data with Line _ -> x | Bars _ -> time_of_x m (Float.round x)

(* ---- Price scale ---- *)

let scale m = m.scale
let is_log m = match m.scale with Log -> true | Linear | Percent | Indexed -> false
let to_y m p = if is_log m then View.log_y p else p
let of_y m y = if is_log m then exp y else y

let set_scale m s =
  m.scale <- s;
  Lod.set_log m.lod (is_log m);
  Candles.set_log m.candles (is_log m);
  (* The y range was in the old mode's units. *)
  m.autoscale <- true;
  autoscale_y m

(* Percent / indexed base: the first visible value. *)
let scale_base m =
  if not (has_data m) then nan
  else
    let #(i0, _) = visible_range m in
    match m.data with Line s -> Series.y s i0 | Bars b -> Bars.close b i0

let set_margins m ~top ~bottom =
  m.margin_top <- top;
  m.margin_bottom <- bottom

let set_right_offset m f = m.right_offset <- f
