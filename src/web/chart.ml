(* Interactive chart widget: a line, or candles over a volume pane, with
   indicators drawn over the price or in panes of their own.

   Panes stack top to bottom: price, volume, then one per indicator that
   needs its own scale. They share the x axis and crosshair; separators
   between them can be dragged.

   Three stacked layers keep redraws proportional to what changed:
     bg      Canvas 2D: background, grid, axis labels   (on view change)
     series  WebGPU or Canvas 2D: line + fill, or candles + volume
                                                        (on view/data change)
     ui      Canvas 2D: crosshair, legend, last value   (on any change)
   Moving the mouse only repaints the ui layer. Frames are scheduled on
   demand, so an idle chart costs nothing. Every colour and font string is
   built once per theme/DPR change, so frames do no string formatting
   beyond the labels themselves.

   The file reads bottom-up: state, then geometry, the three layers, the
   frame that runs them, input, and the public API. The plumbing other
   widgets share is in Surface, Frame, Paint, Pointer and Pane. *)

open Tradecaml

type renderer_kind = Webgpu | Canvas2d

let renderer_name = function Webgpu -> "WebGPU" | Canvas2d -> "Canvas 2D"

(* One series frame on either renderer: the same sequence of draws, each
   backend supplying its own colours. *)
type pass = {
  heatmap : Book.t -> unit;
  rects : top:bool -> Gpu.batches -> unit;
  main : part:[ `Line | `Price | `Area | `Up | `Down ] -> base:float -> clip:View.rect -> unit;
  study : int -> View.rect -> Lod.out -> unit;  (* palette index, clip, line *)
  bubbles : View.rect -> unit;
}

(* Each with its pass, built once when installed: the pass reads the
   theme and paint as it draws, so it needs no rebuilding per frame. *)
type backend = Gpu of Gpu.t * pass | C2d of Canvas.t * pass | Pending

type drag =
  | No_drag
  | Pan of { mutable lx : float; mutable ly : float }
  | Scale_y of { mutable ly : float }
  | Scale_x of { mutable lx : float }
  | Resize of { above : int; mutable ly : float }  (* separator below pane [above] *)
  | Move of {
      d : Drawing.t;
      handle : int;  (* anchor being dragged, or -1 for the whole drawing *)
      a0 : Drawing.anchor;  (* anchors when the drag started *)
      b0 : Drawing.anchor;
      sx : float;  (* where it started, device px *)
      sy : float;
    }

(* An indicator on the chart. *)
type study = {
  ind : Indicator.t;
  color : int;  (* first palette index *)
  lods : Lod.out array;  (* per output *)
  hist : Histogram.out;
  pane : Pane.t option;  (* None: drawn over the price *)
}

(* A track of the user's own timestamped points (Track). *)
type track_view = {
  tr : Track.t;
  tcolor : int;  (* palette index *)
  tpane : Pane.t option;  (* None: drawn over the price *)
}

type stats = {
  work : Frame_stats.t;
  geom : Frame_stats.t;
  series : Frame_stats.t;
  axes : Frame_stats.t;
  overlay : Frame_stats.t;
  interval : Frame_stats.t;
}

type t = {
  surface : Surface.t;  (* layers: bg, series, ui *)
  bg_ctx : Canvas.t;
  mutable backend : backend;
  mutable kind : renderer_kind;
  mutable renderer_gen : int;  (* bumped by each [set_renderer] and by [destroy] *)
  ui_ctx : Canvas.t;
  mutable model : Model.t;  (* what's drawn: [source], or its bricks *)
  source : Model.t;  (* the data, which the API and the feed change *)
  brick_model : Model.t;
  mutable bricks : Bricks.t option;
  mutable brick_src : Bars.t;  (* the source bars the shown bricks come from *)
  mutable theme : Theme.t;
  mutable paint : Paint.t;
  mutable cpaint : Chart_paint.t;
  mutable name : string;
  mutable on_hover : int -> unit;  (* index under the crosshair, -1 for none *)
  mutable last_hover : int;
  mutable sync_time : float;  (* another chart's crosshair time, nan for none *)
  mutable hover_time : float;  (* the time under this chart's crosshair, nan for none *)
  mutable on_view : unit -> unit;  (* the visible range changed *)
  mutable seen_x0 : float;
  mutable seen_x1 : float;
  mutable quiet_view : bool;  (* the next range change came from [set_time_range] *)
  bg_measure : Canvas.measure;
  ui_measure : Canvas.measure;
  mutable axis_w : float;  (* price axis, CSS px *)
  time_h : float;  (* time axis, CSS px *)
  mutable price_dec : int;  (* decimals for prices in legends and tags *)
  fr : Frame.t;  (* scheduling: dirty layers and drivers *)
  mutable animating : bool;
  ptr : Pointer.t;  (* hover is over the plot *)
  mutable drag : drag;
  stats : stats;
  mutable prev_frame : float;
  default_bars : int;  (* bars shown by [reset] *)
  mutable price_pane : Pane.t;  (* on [model]'s plot and view *)
  mutable volume_pane : Pane.t;
  mutable panes : Pane.t array;  (* top to bottom; see [repane] *)
  mutable studies : study list;  (* in the order added *)
  mutable tracks : track_view list;  (* in the order added *)
  all_plot : View.rect;  (* every pane: the clip for dots, which may be in any *)
  mutable track_dots : bool;  (* dots from tracks in [bubbles] this frame *)
  mutable next_color : int;
  (* drawings *)
  mutable drawings : Drawing.t list;  (* bottom to top *)
  mutable selected : Drawing.t option;
  mutable tool : Drawing.kind option;  (* placing this kind on the next click *)
  mutable placing : Drawing.t option;  (* first anchor down, second follows the pointer *)
  mutable magnet : bool;
  mutable on_tool : Drawing.kind option -> unit;
  mutable on_drawings : unit -> unit;  (* drawings added, moved or removed *)
  mutable drawn_at : float;  (* last drawing click, to tell it from a double-click *)
  (* bar chart style *)
  mutable chart_style : Style.t;
  mutable vp : bool;  (* visible-range volume profile *)
  profile : Profile.out;
  sessions : Sessions.out;  (* SVP / TPO styles *)
  mutable markers : Float.Array.t;  (* line-with-markers dots, as rects *)
  mutable n_markers : int;
  mutable book : Book.t option;
  mutable trades : Trades.t;
  mutable footprint : Footprint.t;
  mutable fp_on : bool;  (* footprint style, zoomed in far enough to draw it *)
  mutable bubbles : Float.Array.t;  (* x y r kind *)
  mutable n_bubbles : int;
  mutable ladder : Float.Array.t;  (* the current book at the right edge, as rects *)
  mutable n_ladder : int;
  mutable heat_level : int;
  heat_image : Jsx.t;  (* Canvas 2D: the visible depth as a small image *)
  derived : Style.derived;  (* Heikin-Ashi bars, close series *)
  main_lod : Lod.out;  (* the close line of line styles *)
  (* data feed *)
  mutable session : Feed.session option;
  mutable on_feed : Feed.event -> unit;
}

(* ---- Basics ---- *)

let layer_bg = 0
let layer_series = 1
let layer_ui = 2
let ui_layer t = Surface.layer t.surface layer_ui
let dpr t = Surface.dpr t.surface
let px_w t = Surface.px_width t.surface
let px_h t = Surface.px_height t.surface
let px_of_css t v = v *. dpr t
let plot_right_css t = Surface.width t.surface -. t.axis_w
let plot_bottom_css t = Surface.height t.surface -. t.time_h
let is_bars t = match Model.data t.model with Model.Bars _ -> true | Model.Line _ -> false
let is_log t = match Model.scale t.model with Model.Log -> true | _ -> false
let set_font c t slot = Canvas.font c t.paint.fonts.(slot)
let measure m c slot s = Canvas.measure m c ~font:slot s

(* Dirty bits: [dirty_geom] redraws every layer, [dirty_ui] the overlay. *)
let dirty_geom = 1
let dirty_ui = 2
let request t = Frame.request t.fr
let invalidate t = Frame.invalidate t.fr dirty_geom
let refresh t = Frame.invalidate t.fr (dirty_geom lor dirty_ui)
let refresh_ui t = Frame.invalidate t.fr dirty_ui

let restyle t =
  t.paint <- Paint.make t.theme (dpr t);
  t.cpaint <- Chart_paint.make t.theme (dpr t);
  Canvas.clear_measures t.bg_measure;
  Canvas.clear_measures t.ui_measure

(* Tracks are placed on the source's bars: hidden while bricks are shown. *)
let tracks_on t = is_bars t && t.model == t.source

(* Top to bottom. Kept, not rebuilt per frame and pointer move: call
   whenever the panes, the studies, the tracks or the kind of data change. *)
let repane t =
  let rest = List.filter_map (fun s -> s.pane) t.studies @ List.filter_map (fun k -> k.tpane) t.tracks in
  t.panes <- Array.of_list (if is_bars t then t.price_pane :: t.volume_pane :: rest else t.price_pane :: rest)

(* Bottom of the plotting area: the last pane's bottom. *)
let plot_bottom_px t = Pane.bottom t.panes

let output_color t (s : study) k =
  let k = match Indicator.spec s.ind with Bollinger _ when k = 2 -> 1 | _ -> k in
  (s.color + k) mod Array.length t.theme.palette

(* Bars whose slot overlaps the view: [i0, i1). *)
let visible_bars t =
  let v = Model.view t.model and n = Model.length t.model in
  (Int.max 0 (int_of_float (Float.ceil (v.x0 -. 0.5))),
   Int.min n (int_of_float (Float.floor (v.x1 +. 0.5)) + 1))

(* The candle (possibly a merged group) holding bar [i]: where its group
   starts, which may be before the first bar, and its first and last bar. *)
let group_start t i =
  let o = Model.candles t.model in
  match Model.data t.model with
  | Model.Bars _ -> ((i + Candles.origin o) land lnot (Candles.group o - 1)) - Candles.origin o
  | Model.Line _ -> i

let group_first t i = Int.max 0 (group_start t i)

let group_last t i =
  match Model.data t.model with
  | Model.Bars _ -> Int.min (Model.length t.model - 1) (group_start t i + Candles.group (Model.candles t.model) - 1)
  | Model.Line _ -> i

let session_mode t =
  match t.chart_style with
  | Style.Svp -> Some Sessions.Volume
  | Style.Tpo -> Some Sessions.Tpo
  | Style.Candles | Style.Hollow | Style.Volume_candles | Style.Heikin_ashi | Style.Bars
  | Style.High_low | Style.Columns | Style.Line | Style.Markers | Style.Step | Style.Area
  | Style.Hlc_area | Style.Baseline | Style.Footprint | Style.Heatmap | Style.Renko | Style.Line_break
  | Style.Kagi | Style.Point_figure -> None

let session_rects t = match session_mode t with Some _ -> Sessions.length t.sessions | None -> 0
let heat_on t = is_bars t && match t.chart_style with Style.Heatmap -> true | _ -> false

let line_style t =
  is_bars t
  &&
  match t.chart_style with
  | Style.Line | Style.Markers | Style.Step | Style.Area | Style.Hlc_area | Style.Baseline
  | Style.Heatmap -> true
  | _ -> false

(* ---- Scales of the indicator and track panes ---- *)

let scratch = Series.range ()

(* [acc] widened by [r]. *)
let acc = Series.range ()

let widen (r : Series.range) =
  acc.lo <- Float.min acc.lo r.lo;
  acc.hi <- Float.max acc.hi r.hi

let reset_acc () =
  acc.lo <- infinity;
  acc.hi <- neg_infinity

(* A study's outputs over bars [i0, i1) into [acc]; histograms include 0. *)
let widen_study (s : study) i0 i1 =
  let styles = Indicator.styles s.ind in
  Array.iteri
    (fun k out ->
      Series.minmax out i0 i1 scratch;
      widen scratch;
      match styles.(k) with
      | Indicator.Histogram ->
          acc.lo <- Float.min acc.lo 0.;
          acc.hi <- Float.max acc.hi 0.
      | Indicator.Line -> ())
    (Indicator.outputs s.ind)

let scale_pane t (s : study) (p : Pane.t) =
  Pane.follow p (Model.view t.model);
  match Indicator.fixed_range s.ind with
  | Some (lo, hi) -> Pane.set_y p ~lo ~hi ~dpr:(dpr t)
  | None ->
      let i0, i1 = visible_bars t in
      reset_acc ();
      widen_study s i0 i1;
      Pane.fit p ~lo:acc.lo ~hi:acc.hi ~dpr:(dpr t)

(* Seconds per bar: the feed's interval, or the smallest recent gap. *)
let bar_seconds t b =
  match t.session with
  | Some s -> Interval.seconds (Feed.interval s)
  | None ->
      let n = Bars.length b and best = ref infinity in
      for i = Int.max 1 (n - 32) to n - 1 do
        best := Float.min !best (Bars.time b i -. Bars.time b (i - 1))
      done;
      if !best > 0. && !best < infinity then !best else 1.

(* Range of a track's values over the view, including the point before it
   (a step holds its value into the view). *)
let track_range (k : track_view) (v : View.t) (r : Series.range) =
  let s = Track.placed k.tr in
  let n = Series.length s in
  let k0 = Int.max 0 (Series.lower_bound s (Float_u.of_float v.x0) 0 n - 1) in
  let k1 = Series.upper_bound s (Float_u.of_float v.x1) k0 n in
  Series.minmax s k0 k1 r

let scale_track_pane t (k : track_view) (p : Pane.t) =
  let v = Model.view t.model in
  Pane.follow p v;
  track_range k v scratch;
  Pane.fit p ~lo:scratch.lo ~hi:scratch.hi ~dpr:(dpr t)

(* ---- Point geometry: dots and marker rects ---- *)

(* Room in [bubbles] for [n] more dots, keeping the ones there. *)
let reserve_bubbles t n =
  let need = 4 * (t.n_bubbles + n) in
  if need > Float.Array.length t.bubbles then begin
    let bs = Float.Array.create (need + (need / 2)) in
    Float.Array.blit t.bubbles 0 bs 0 (4 * t.n_bubbles);
    t.bubbles <- bs
  end

let push_bubble t x y r kind =
  let p = 4 * t.n_bubbles in
  Float.Array.set t.bubbles p x;
  Float.Array.set t.bubbles (p + 1) y;
  Float.Array.set t.bubbles (p + 2) r;
  Float.Array.set t.bubbles (p + 3) kind;
  t.n_bubbles <- t.n_bubbles + 1

(* A dots track's points as bubbles: buys in kind 0, sells in kind 1. *)
let track_bubbles t (k : track_view) lod =
  let pts = Lod.points lod and n = Lod.length lod in
  reserve_bubbles t n;
  let kind = match Track.style k.tr with Track.Buys -> 0. | _ -> 1. in
  for j = 0 to n - 1 do
    let x = Float.Array.get pts (2 * j) in
    if x < Lod.break then push_bubble t x (Float.Array.get pts ((2 * j) + 1)) (3.5 *. dpr t) kind
  done;
  t.track_dots <- true

(* A track's line, or its dots appended to [bubbles]. *)
let track_geometry t (k : track_view) =
  let m = t.model in
  let yv, rect = match k.tpane with Some p -> (p.yv, p.rect) | None -> (Model.view m, Model.plot m) in
  let lod = Track.lod k.tr in
  Lod.set_log lod (Option.is_none k.tpane && is_log t);
  Lod.compute (Track.placed k.tr) yv rect lod;
  match Track.style k.tr with
  | Track.Line -> ()
  | Track.Step -> Lod.stepped lod
  | Track.Buys | Track.Sells -> track_bubbles t k lod

let[@inline] put_rect a k x0 y0 x1 y1 kind =
  let p = k * Candles.stride in
  Float.Array.unsafe_set a p x0;
  Float.Array.unsafe_set a (p + 1) y0;
  Float.Array.unsafe_set a (p + 2) x1;
  Float.Array.unsafe_set a (p + 3) y1;
  Float.Array.unsafe_set a (p + 4) kind

(* A dot at [x, y] as two overlapping rects in a plus, in the line's
   colour (kind 16): at this size it reads as round. *)
let push_marker t ~h x y =
  let x = Float.round x and y = Float.round y in
  let k = t.n_markers and r = Float.max 1. (Float.floor (h /. 2.)) in
  put_rect t.markers k (x -. h) (y -. h +. r) (x +. h +. 1.) (y +. h +. 1. -. r) 16.;
  put_rect t.markers (k + 1) (x -. h +. r) (y -. h) (x +. h +. 1. -. r) (y +. h +. 1.) 16.;
  t.n_markers <- t.n_markers + 2

(* Dots on the close line, one per bar when bars are wide enough. *)
let markers t ~group =
  t.n_markers <- 0;
  let v = Model.view t.model and pr = Model.plot t.model in
  let px_per_bar = pr.width /. (v.x1 -. v.x0) in
  match t.chart_style with
  | Style.Markers when group = 1 && px_per_bar >= 3.5 *. dpr t ->
      let n = Lod.length t.main_lod and pts = Lod.points t.main_lod in
      let need = 2 * n * Candles.stride in
      if need > Float.Array.length t.markers then t.markers <- Float.Array.create (need + (need / 2));
      (* Odd sizes centre on the line; about twice its width. *)
      let h = Float.floor (Float.max 1. (Float.min (2. *. dpr t) (px_per_bar *. 0.3))) in
      for i = 0 to n - 1 do
        let x = Float.Array.get pts (2 * i) in
        if x < Lod.break then push_marker t ~h x (Float.Array.get pts ((2 * i) + 1))
      done
  | _ -> ()

(* ---- Heatmap geometry ---- *)

(* A price's y on the plot, log-aware. *)
let price_y t (v : View.t) (pr : View.rect) p =
  pr.top +. ((v.y1 -. (if is_log t then View.log_y p else p)) *. (pr.height /. (v.y1 -. v.y0)))

let biggest_trade bk fp i0 i1 =
  let biggest = ref 0. in
  for i = i0 to i1 do
    if Book.has_depth bk i then biggest := Float.max !biggest (Footprint.trade_size fp i 0)
  done;
  !biggest

(* Trades as bubbles sized by the square root of their share of the
   biggest, from 2 px up to the bar's width. *)
let trade_bubbles t bk ~i0 ~i1 =
  let fp = t.footprint in
  let v = Model.view t.model and pr = Model.plot t.model and d = dpr t in
  let sx = pr.width /. (v.x1 -. v.x0) and biggest = biggest_trade bk fp i0 i1 in
  let rmax = Float.min (14. *. d) (Float.max (3. *. d) (sx *. 1.4)) in
  let need = 4 * (i1 - i0 + 1) * 2 in
  if need > Float.Array.length t.bubbles then t.bubbles <- Float.Array.create (need + (need / 2));
  if biggest > 0. then
    for i = i0 to i1 do
      if Book.has_depth bk i then for q = 0 to 1 do
        let r = rmax *. sqrt (Footprint.trade_size fp i q /. biggest) in
        if r >= 2. *. d then
          push_bubble t (pr.left +. ((float_of_int i -. v.x0) *. sx)) (price_y t v pr (Footprint.trade_price fp i q)) r
            (if Footprint.trade_buy fp i q then 0. else 1.)
      done
    done

(* The right edge shows the latest snapshot, including removals.
   Width follows the square root of lots and colour comes from the resting side. *)
let book_ladder t bk =
  let v = Model.view t.model and pr = Model.plot t.model in
  let rows = Book.rows bk and tick = Book.tick bk and peak = ref 1 in
  for r = 0 to rows - 1 do peak := Int.max !peak (abs (Book.latest bk r)) done;
  let need = rows * Candles.stride in
  if need > Float.Array.length t.ladder then t.ladder <- Float.Array.create need;
  let width = pr.width *. 0.09 /. sqrt (float_of_int !peak) and right = pr.left +. pr.width in
  for r = 0 to rows - 1 do
    let lots = Book.latest bk r in
    if lots <> 0 then begin
      let lo = float_of_int (Book.row0 bk + r) *. tick in
      let y0 = Float.round (price_y t v pr (lo +. tick)) and y1 = Float.round (price_y t v pr lo) in
      if y1 > pr.top && y0 < pr.top +. pr.height then begin
        let w = Float.max 1. (Float.round (width *. sqrt (float_of_int (abs lots)))) in
        put_rect t.ladder t.n_ladder (right -. w) y0 right (Float.max (y0 +. 1.) (y1 -. 1.))
          (if lots > 0 then 2. else 3.);
        t.n_ladder <- t.n_ladder + 1
      end
    end
  done

(* Trade bubbles (zoomed in far enough to tell bars apart) and the current
   book as bars against the right edge. *)
let heat_geometry t bars ~group =
  t.n_bubbles <- 0;
  t.n_ladder <- 0;
  match t.book with
  | None -> ()
  | Some bk ->
      let k = ref 0 in
      while 1 lsl !k < group do incr k done;
      t.heat_level <- !k;
      if group <= 2 then begin
        Footprint.record t.footprint bars t.trades;
        let i0, i1 = visible_bars t in
        if i0 < i1 then trade_bubbles t bk ~i0 ~i1:(i1 - 1)
      end;
      book_ladder t bk

(* ---- Price axis ---- *)

(* The %, log and auto toggles in the corner under the price axis. *)
let corner_labels = [| "%"; "log"; "A" |]

let corner_on t k =
  match (k, Model.scale t.model) with
  | 0, Model.Percent | 1, Model.Log -> true
  | 2, _ -> Model.autoscale t.model
  | _ -> false

let percent_text p = (if p >= 0. then "+" else "") ^ Text.fixed 2 p ^ "%"
let price_fmt t v = Ticks.format_number ~decimals:t.price_dec v

(* A price as the price axis shows it in the current mode. *)
let price_text t price =
  let m = t.model in
  let base = Model.scale_base m in
  match Model.scale m with
  | Model.Percent when base > 0. -> percent_text ((price /. base -. 1.) *. 100.)
  | Model.Indexed when base > 0. -> Text.fixed 2 (100. *. price /. base)
  | _ -> price_fmt t price

(* The price pane's ticks in the current mode, in label units (price,
   percent or index) placed on the view's y. *)
let price_ticks t =
  let m = t.model in
  let v = Model.view m and base = Model.scale_base m in
  let count = Int.max 2 (int_of_float ((Model.plot m).height /. dpr t /. 46.)) in
  let lo = Model.of_y m v.y0 and hi = Model.of_y m v.y1 in
  (* Prices in tags and legends: a decimal more than a linear axis would use. *)
  t.price_dec <- Int.max 2 ((Ticks.numeric ~lo ~hi ~count).decimals + 1);
  let p = t.price_pane in
  match Model.scale m with
  | Model.Log -> Pane.set_ticks p (Ticks.log ~lo ~hi ~count) ~at:(fun p -> Model.to_y m p)
  | Model.Percent when base > 0. ->
      let pct p = (p /. base -. 1.) *. 100. in
      Pane.set_ticks p (Ticks.numeric ~lo:(pct lo) ~hi:(pct hi) ~count) ~base
        ~at:(fun q -> base *. (1. +. (q /. 100.)))
        ~label:(fun d q -> (if q > 0. then "+" else "") ^ Text.fixed d q ^ "%")
  | Model.Indexed when base > 0. ->
      Pane.set_ticks p (Ticks.numeric ~lo:(100. *. lo /. base) ~hi:(100. *. hi /. base) ~count) ~base
        ~at:(fun q -> base *. q /. 100.)
  | _ -> Pane.set_ticks p (Ticks.numeric ~lo ~hi ~count)

(* ---- What's displayed: the source, or bricks made from it ---- *)

(* Draw [m]; the panes follow its plot and view. [false] if it already was. *)
let show_model t m =
  t.model != m
  && begin
       Model.set_scale m (Model.scale t.model);
       Model.set_autoscale m (Model.autoscale t.model);
       t.model <- m;
       t.price_pane <- Pane.create ~rect:(Model.plot m) ~yv:(Model.view m) t.price_pane.weight;
       t.volume_pane <- Pane.create ~rect:(Model.volume_plot m) t.volume_pane.weight;
       repane t;
       true
     end

(* Show new bricks from the first one. *)
let reshow t bm now =
  Model.set_data bm (Model.Bars now);
  Model.show_last bm t.default_bars

(* Rebuilt for history in front: the view stays the same distance from the end. *)
let rebase bm now (v : View.t) ~was =
  let x0 = v.x0 -. float_of_int was and x1 = v.x1 -. float_of_int was in
  Model.set_data bm (Model.Bars now);
  v.x0 <- x0 +. float_of_int (Bars.length now);
  v.x1 <- x1 +. float_of_int (Bars.length now)

(* Near the first brick: point the source's view at its start, so the
   feed fetches older history. *)
let want_history t =
  let sv = Model.view t.source in
  sv.x0 <- 0.;
  sv.x1 <- 1.

(* Bricks of [kind] made from [src] and shown, kept in step with it. *)
let sync_bricks t kind src =
  let fresh = match t.bricks with Some bk -> Bricks.kind bk <> kind | None -> true in
  if fresh then t.bricks <- Some (Bricks.create kind);
  let bk = Option.get t.bricks and bm = t.brick_model in
  let before = Bricks.bars bk and v = Model.view bm and was = Model.length bm in
  let follow = t.model == bm && float_of_int (was - 1) >= v.x0 && float_of_int (was - 1) <= v.x1 in
  Bricks.sync bk src;
  let now = Bricks.bars bk in
  let n = Bars.length now and switched = show_model t bm in
  let replaced = switched || fresh || src != t.brick_src in
  if replaced || now != before then begin
    if replaced || not (Model.has_data bm) then reshow t bm now else rebase bm now v ~was;
    t.brick_src <- src
  end
  else if follow && n > was then View.pan_x v (float_of_int (n - was));
  if v.x0 < View.span_x v then want_history t

let sync_display t =
  match (Style.bricks t.chart_style, Model.data t.source) with
  | Some kind, Model.Bars src -> sync_bricks t kind src
  | _ -> if show_model t t.source && Model.has_data t.source then Model.show_last t.source t.default_bars

(* ---- Geometry ---- *)

(* Indicators and tracks follow the bars, and their panes rescale. *)
let update_studies t b =
  List.iter
    (fun st ->
      Indicator.update st.ind b;
      Option.iter (scale_pane t st) st.pane)
    t.studies;
  if tracks_on t then begin
    let interval = bar_seconds t b in
    List.iter
      (fun k ->
        Track.sync k.tr b ~interval;
        Option.iter (scale_track_pane t k) k.tpane)
      t.tracks
  end

(* The price data's own range into [acc]: line styles scale to the closes,
   Heikin-Ashi to its own bars. [false] when the model's bars don't count. *)
let widen_data t i0 i1 =
  match (Model.data t.model, t.chart_style) with
  | Model.Bars b, (Style.Line | Style.Markers | Style.Step | Style.Area | Style.Baseline) ->
      Series.minmax (Style.closes t.derived b) i0 i1 scratch;
      widen scratch;
      false
  | Model.Bars b, Style.Heikin_ashi ->
      Bars.price_range (Style.heikin_ashi t.derived b) i0 i1 scratch;
      widen scratch;
      true
  | _ -> true

(* Overlays drawn over the price widen its range. *)
let widen_overlays t i0 i1 =
  List.iter (fun st -> if Option.is_none st.pane then Array.iter (fun out ->
      Series.minmax out i0 i1 scratch;
      widen scratch) (Indicator.outputs st.ind)) t.studies;
  if tracks_on t then
    List.iter
      (fun k ->
        if Option.is_none k.tpane then begin
          track_range k (Model.view t.model) scratch;
          widen scratch
        end)
      t.tracks

let autoscale t =
  let i0, i1 = Model.visible t.model in
  reset_acc ();
  let data = widen_data t i0 i1 in
  widen_overlays t i0 i1;
  Model.autoscale_y ~data ~lo:acc.lo ~hi:acc.hi t.model

(* The widest price label sets the axis width, which sets the plot width.
   It only shrinks by more than 10 px, so it doesn't flicker. *)
let fit_axis t ps =
  let c = t.bg_ctx and widest = ref 0. in
  set_font c t Paint.f_axis;
  let measure_all labels =
    Array.iter (fun s -> widest := Float.max !widest (measure t.bg_measure c Paint.f_axis s)) labels
  in
  Array.iter (fun (p : Pane.t) -> measure_all p.labels) t.panes;
  if Model.has_data t.model then
    widest := Float.max !widest (measure t.bg_measure c Paint.f_axis (price_text t (Model.last_value t.model)));
  let want = Float.max 56. (Float.ceil ((!widest /. dpr t) +. 22.)) in
  if want > t.axis_w || want < t.axis_w -. 10. then t.axis_w <- want;
  let width = Float.round (px_of_css t (plot_right_css t)) in
  Array.iter (fun (p : Pane.t) -> p.rect.width <- width) ps

let compute_candles t bars =
  let m = t.model in
  Candles.compute bars (Model.view m) ~price:(Model.plot m) ~volume:(Model.volume_plot m)
    ~min_px:(Float.max 3. (2.5 *. dpr t)) ~wick:(Float.max 1. (Float.floor (dpr t))) (Model.candles m)

(* Candles, or no candles where the footprint draws its own. *)
let candle_geometry t b shown =
  let v = Model.view t.model and plot = Model.plot t.model in
  t.fp_on <- false;
  (match t.chart_style with
  | Style.Footprint ->
      Footprint.record t.footprint b t.trades;
      t.fp_on <- plot.width /. (v.x1 -. v.x0) >= 52. *. dpr t
  | _ -> ());
  Candles.set_layout (Model.candles t.model) (if t.fp_on then Candles.Hidden else Style.layout t.chart_style);
  compute_candles t shown

(* Session profiles; zoomed out too far for TPO blocks, candles instead. *)
let session_geometry t b shown mode =
  let d = dpr t and tpo = match mode with Sessions.Tpo -> true | Sessions.Volume -> false in
  Sessions.compute b (Model.view t.model) (Model.plot t.model) ~mode ~log:(is_log t)
    ~row_px:(Float.round ((if tpo then 7. else 5.) *. d)) ~min_px:((if tpo then 48. else 36.) *. d)
    ~line:(Float.max 1. (Float.floor d)) t.sessions;
  if tpo && not (Sessions.active t.sessions) then begin
    Candles.set_layout (Model.candles t.model) Candles.Body;
    compute_candles t shown
  end

let profile_geometry t b =
  let plot = Model.plot t.model and d = dpr t in
  Profile.compute b (Model.view t.model) plot ~log:(is_log t) ~row_px:(Float.round (5. *. d))
    ~width:(Float.round (plot.width *. 0.22)) ~line:(Float.max 1. (Float.floor d)) t.profile

(* The close line of line styles, with markers or steps. *)
let line_geometry t b ~group ~origin =
  Lod.set_log t.main_lod (is_log t);
  Lod.compute_grouped (Style.closes t.derived b) (Model.view t.model) (Model.plot t.model) ~group ~origin t.main_lod;
  (match t.chart_style with Style.Step when group = 1 -> Lod.stepped t.main_lod | _ -> ());
  markers t ~group

(* Study lines and histograms, one stroke or bar per candle group. *)
let study_geometry t ~group ~origin =
  let v = Model.view t.model and plot = Model.plot t.model in
  List.iter
    (fun st ->
      let yv, rect = match st.pane with Some p -> (p.yv, p.rect) | None -> (v, plot) in
      let styles = Indicator.styles st.ind in
      Array.iteri
        (fun k out ->
          match styles.(k) with
          | Indicator.Line ->
              Lod.set_log st.lods.(k) (Option.is_none st.pane && is_log t);
              Lod.compute_grouped out yv rect ~group ~origin st.lods.(k)
          | Indicator.Histogram -> Histogram.compute out yv rect ~group ~origin st.hist)
        (Indicator.outputs st.ind))
    t.studies

let bars_geometry t b =
  let shown = match t.chart_style with Style.Heikin_ashi -> Style.heikin_ashi t.derived b | _ -> b in
  candle_geometry t b shown;
  let o = Model.candles t.model in
  let group = Candles.group o and origin = Candles.origin o in
  Option.iter (session_geometry t b shown) (session_mode t);
  if t.vp then profile_geometry t b;
  if line_style t then line_geometry t b ~group ~origin else t.n_markers <- 0;
  if heat_on t then heat_geometry t b ~group
  else begin
    t.n_bubbles <- 0;
    t.n_ladder <- 0
  end;
  study_geometry t ~group ~origin;
  t.track_dots <- false;
  t.all_plot.width <- (Model.plot t.model).width;
  t.all_plot.height <- plot_bottom_px t;
  if tracks_on t then List.iter (track_geometry t) t.tracks

(* Indicators first: overlays widen the price scale, and pane labels count
   towards the axis width, which the series geometry needs. *)
let update_geometry t =
  sync_display t;
  (* Older history when the view nears the left edge (one request at a time). *)
  Option.iter Feed.backfill t.session;
  let m = t.model and ps = t.panes in
  Pane.stack ps ~total:(Float.round (px_of_css t (plot_bottom_css t)));
  if not (is_bars t) then (Model.volume_plot m).height <- 0.;
  (match Model.data m with Model.Bars b -> update_studies t b | Model.Line _ -> ());
  if Model.autoscale m then autoscale t;
  price_ticks t;
  fit_axis t ps;
  match Model.data m with
  | Model.Line s -> Lod.compute s (Model.view m) (Model.plot m) (Model.lod m)
  | Model.Bars b -> bars_geometry t b

(* ---- Series layer ---- *)

(* The close line of line styles: a plain line, a line filled to the
   pane's bottom, or the two sides of a baseline in the middle of the pane,
   each filled towards it. *)
let main_line t main =
  let pr = Model.plot t.model in
  let bottom = pr.top +. pr.height in
  match t.chart_style with
  | Style.Line | Style.Markers | Style.Step | Style.Hlc_area -> main ~part:`Line ~base:bottom ~clip:pr
  | Style.Heatmap -> main ~part:`Price ~base:bottom ~clip:pr
  | Style.Area -> main ~part:`Area ~base:bottom ~clip:pr
  | Style.Baseline ->
      let base = Float.round (pr.top +. (pr.height /. 2.)) in
      main ~part:`Up ~base ~clip:{ pr with View.height = base -. pr.top };
      main ~part:`Down ~base ~clip:{ pr with View.top = base; height = bottom -. base }
  | Style.Candles | Style.Hollow | Style.Volume_candles | Style.Heikin_ashi | Style.Bars
  | Style.High_low | Style.Columns | Style.Svp | Style.Tpo | Style.Footprint | Style.Renko
  | Style.Line_break | Style.Kagi | Style.Point_figure -> ()

(* Lines of every study, then of line tracks, in order. *)
let study_lines t study =
  List.iter
    (fun st ->
      let clip = match st.pane with Some p -> p.rect | None -> Model.plot t.model in
      Array.iteri
        (fun k -> function Indicator.Line -> study (output_color t st k) clip st.lods.(k) | Indicator.Histogram -> ())
        (Indicator.styles st.ind))
    t.studies;
  if tracks_on t then
    List.iter
      (fun k ->
        match Track.style k.tr with
        | Track.Line | Track.Step ->
            study k.tcolor (match k.tpane with Some p -> p.rect | None -> Model.plot t.model) (Track.lod k.tr)
        | Track.Buys | Track.Sells -> ())
      t.tracks

(* Every rectangle batch under the lines, bottom first: book ladder,
   volume profile, sessions, candles, volume, histograms. *)
let rect_batches t emit =
  let m = t.model in
  let plot = Model.plot m and o = Model.candles m in
  let nc = Candles.candle_rects o in
  emit t.ladder 0 t.n_ladder plot;
  emit (Profile.rects t.profile) 0 (if t.vp then Profile.length t.profile else 0) plot;
  emit (Sessions.rects t.sessions) 0 (session_rects t) plot;
  emit (Candles.rects o) 0 nc plot;
  emit (Candles.rects o) nc (Candles.volume_rects o) (Model.volume_plot m);
  List.iter
    (fun st ->
      match st.pane with
      | Some p when Histogram.length st.hist > 0 -> emit (Histogram.rects st.hist) 0 (Histogram.length st.hist) p.rect
      | _ -> ())
    t.studies

let draw_bars t pass =
  let plot = Model.plot t.model in
  (match t.book with Some bk when heat_on t -> pass.heatmap bk | _ -> ());
  pass.rects ~top:false (rect_batches t);
  main_line t pass.main;
  study_lines t pass.study;
  if t.n_markers > 0 then pass.rects ~top:true (fun emit -> emit t.markers 0 t.n_markers plot);
  pass.bubbles (if t.track_dots then t.all_plot else plot)

let study_width t = Float.max 1. (1.25 *. dpr t)

let main_width t = t.theme.line_width *. dpr t

let gpu_pass t g =
  let a = Theme.with_alpha in
  let main ~part ~base ~clip =
    let th = t.theme in
    let color, fill =
      match part with
      | `Line -> (th.line, None)
      | `Price -> (th.text_strong, None)
      | `Area -> (th.line, Some (th.fill_top, th.fill_bottom))
      | `Up -> (th.up, Some (a th.up 0.28, a th.up 0.03))
      | `Down -> (th.down, Some (a th.down 0.03, a th.down 0.28))
    in
    Gpu.line g ~color ~width:(main_width t) ?fill ~base ~clip (Lod.points t.main_lod) (Lod.length t.main_lod)
  in
  {
    heatmap = (fun bk -> Gpu.heatmap g bk (Model.view t.model) (Model.plot t.model) ~k:t.heat_level ~log:(is_log t) ~stops:t.theme.heat);
    rects = (fun ~top batches -> Gpu.rects ~top g ~colors:t.cpaint.kind_rgba batches);
    main;
    study = (fun color clip lod -> Gpu.line g ~color:t.theme.palette.(color) ~width:(study_width t) ~clip (Lod.points lod) (Lod.length lod));
    bubbles = (fun clip -> Gpu.bubbles g ~colors:t.cpaint.kind_rgba t.bubbles ~count:t.n_bubbles ~clip);
  }

let c2d_pass t c =
  let line color clip = Canvas.draw_line c ~color ~width:(main_width t) ~clip (Lod.points t.main_lod) (Lod.length t.main_lod) in
  let area line top bottom base clip =
    Canvas.draw_area c ~line ~width:(main_width t) ~fill_top:top ~fill_bottom:bottom ~base ~clip (Lod.points t.main_lod) (Lod.length t.main_lod)
  in
  let main ~part ~base ~clip =
    let p = t.paint and cp = t.cpaint in
    match part with
    | `Line -> line p.line clip
    | `Price -> line p.text_strong clip
    | `Area -> area p.line cp.series.fill_top cp.series.fill_bottom base clip
    | `Up -> area p.up cp.up_strong cp.up_faint base clip
    | `Down -> area p.down cp.down_faint cp.down_strong base clip
  in
  {
    heatmap = (fun bk -> C2d.heatmap c ~image:t.heat_image bk (Model.view t.model) (Model.plot t.model) ~k:t.heat_level ~log:(is_log t) ~stops:t.theme.heat);
    rects = (fun ~top:_ batches -> batches (fun rs first count clip -> C2d.draw_rects c ~colors:t.cpaint.kinds ~clip rs ~first ~count));
    main;
    study = (fun color clip lod -> Canvas.draw_line c ~color:t.paint.palette.(color) ~width:(study_width t) ~clip (Lod.points lod) (Lod.length lod));
    bubbles = (fun clip -> C2d.draw_bubbles c ~colors:t.cpaint.kinds t.bubbles ~count:t.n_bubbles ~clip);
  }

let draw_gpu t g pass =
  Gpu.begin_frame g;
  (match Model.data t.model with
  | Model.Line _ ->
      let th = t.theme and lod = Model.lod t.model in
      Gpu.line g ~color:th.line ~width:(main_width t) ~fill:(th.fill_top, th.fill_bottom)
        ~clip:(Model.plot t.model) (Lod.points lod) (Lod.length lod)
  | Model.Bars _ -> draw_bars t pass);
  Gpu.end_frame g

let draw_c2d t c pass =
  Canvas.clear c (px_w t) (px_h t);
  match Model.data t.model with
  | Model.Line _ ->
      let lod = Model.lod t.model in
      C2d.draw_series c t.cpaint.series ~plot:(Model.plot t.model) (Lod.points lod) (Lod.length lod)
  | Model.Bars _ -> draw_bars t pass

let draw_series t = match t.backend with Pending -> () | Gpu (g, p) -> draw_gpu t g p | C2d (c, p) -> draw_c2d t c p

(* ---- Background layer: grids, axes, and the styles drawn in Canvas 2D ---- *)

(* The visible volume maximum, by the top of the volume pane. *)
let draw_volume_scale t ~right =
  let vol = Model.volume_plot t.model and d = dpr t in
  let vtop = Candles.volume_top (Model.candles t.model) in
  if is_bars t && vtop > 0. && vol.height > 30. *. d then
    Canvas.fill_text t.bg_ctx (Text.compact (vtop /. 1.1)) (right +. (10. *. d))
      (Float.round (vol.top +. (vol.height *. (1. -. (1. /. 1.1)))))

(* Reference levels (RSI's 30/70) dashed, with the band between two shaded. *)
let draw_levels t st (p : Pane.t) ~right =
  let c = t.bg_ctx and cp = t.cpaint and levels = Indicator.levels st.ind in
  if Array.length levels = 2 then begin
    let y0 = View.py p.yv p.rect levels.(1) and y1 = View.py p.yv p.rect levels.(0) in
    Canvas.fill_style c cp.bands.(output_color t st 0);
    Canvas.fill_rect c 0. y0 right (y1 -. y0)
  end;
  if Array.length levels > 0 then begin
    Canvas.stroke_style c cp.level;
    Canvas.set_dash c cp.dash_level;
    Canvas.begin_path c;
    Array.iter (fun lv -> Canvas.hline c 0. right (View.py p.yv p.rect lv)) levels;
    Canvas.stroke c;
    Canvas.set_dash c t.paint.no_dash
  end

let draw_pane_grids t ~right =
  let grid p = Pane.draw_grid t.bg_ctx t.paint ~dpr:(dpr t) ~right p in
  List.iter (fun st -> Option.iter (fun p -> grid p; draw_levels t st p ~right) st.pane) t.studies;
  List.iter (fun k -> Option.iter grid k.tpane) t.tracks

(* Vertical lines at time ticks: the strongest ticks (day, month...) in the
   strong grid colour. *)
let draw_time_grid t ticks ~base ~bottom =
  let c = t.bg_ctx and v = Model.view t.model and pr = Model.plot t.model in
  let lines strong =
    Canvas.stroke_style c (if strong then t.paint.grid_strong else t.paint.grid);
    Canvas.begin_path c;
    Array.iter (fun k -> if (k.Ticks.weight > base) = strong then Canvas.vline c (View.px v pr k.t) 0. bottom) ticks;
    Canvas.stroke c
  in
  lines false;
  lines true

(* Labels that fit inside the plot, strong ones in bold. *)
let draw_time_labels t ticks ~base ~bottom =
  let c = t.bg_ctx and p = t.paint and v = Model.view t.model and pr = Model.plot t.model in
  let y = bottom +. (t.time_h *. dpr t /. 2.) +. dpr t and current = ref (-1) in
  Canvas.text_align c p.center;
  Array.iter
    (fun k ->
      let x = View.px v pr k.Ticks.t and strong = k.weight > base in
      let slot = if strong then Paint.f_axis_bold else Paint.f_axis in
      if slot <> !current then begin
        set_font c t slot;
        Canvas.fill_style c (if strong then p.text_strong else p.text);
        current := slot
      end;
      let half = measure t.bg_measure c slot k.label /. 2. in
      if x -. half > 0. && x +. half < pr.width then Canvas.fill_text c k.label (Float.round x) y)
    ticks

let draw_time_axis t ~bottom =
  let m = t.model in
  let px_per_x = (Model.plot m).width /. dpr t /. View.span_x (Model.view m) in
  let ticks = Model.x_ticks m ~px_per_x ~min_px:84. in
  let base = Array.fold_left (fun a k -> Int.min a k.Ticks.weight) 3 ticks in
  draw_time_grid t ticks ~base ~bottom;
  draw_time_labels t ticks ~base ~bottom

(* The footprint and the bricks draw on the background in Canvas 2D, so
   they look the same on both renderers. *)
let draw_footprint t =
  match Model.data t.model with
  | Model.Bars b when t.fp_on && Bars.length b > 0 (* a feed's first page may not have arrived *) ->
      let i0, i1 = visible_bars t in
      Footprint_view.draw t.bg_ctx t.paint ~up:t.cpaint.fp_up ~down:t.cpaint.fp_down ~dpr:(dpr t) t.model b
        t.footprint ~i0 ~i1
  | _ -> ()

let draw_bricks t =
  match (t.bricks, t.chart_style, Model.data t.model) with
  | Some bk, ((Style.Kagi | Style.Point_figure) as s), Model.Bars b when b == Bricks.bars bk ->
      let i0, i1 = visible_bars t in
      let kagi = match s with Style.Kagi -> true | _ -> false in
      Bricks_view.draw t.bg_ctx t.paint ~dpr:(dpr t) t.model b bk ~kagi ~i0 ~i1
  | _ -> ()

(* The price axis border and the line under every pane. *)
let draw_borders t ~w ~h =
  let c = t.bg_ctx and right = (Model.plot t.model).width in
  Canvas.stroke_style c t.paint.border;
  Canvas.begin_path c;
  Canvas.vline c right 0. h;
  Array.iter (fun (p : Pane.t) -> Canvas.hline c 0. w (p.rect.top +. p.rect.height)) t.panes;
  Canvas.stroke c

let draw_bg t =
  let c = t.bg_ctx and m = t.model and d = dpr t in
  let w = px_w t and h = px_h t in
  let right = (Model.plot m).width in
  Canvas.fill_style c t.paint.bg;
  Canvas.fill_rect c 0. 0. w h;
  Pane.draw_grid c t.paint ~dpr:d ~right t.price_pane;
  draw_volume_scale t ~right;
  draw_pane_grids t ~right;
  if Model.has_data m then draw_time_axis t ~bottom:(plot_bottom_px t);
  draw_footprint t;
  draw_bricks t;
  draw_borders t ~w ~h

(* ---- Overlay layer: drawings, crosshair, tags and legend ---- *)

(* Rounded tag centred vertically on [y]; [`Left] puts its left edge at x. *)
let draw_label t ~x ~y ~align text ~bg ~fg =
  let c = t.ui_ctx and d = dpr t in
  set_font c t Paint.f_tag;
  let w = measure t.ui_measure c Paint.f_tag text +. (12. *. d) and hh = 20. *. d in
  let x0 = match align with `Left -> x | `Center -> x -. (w /. 2.) in
  let x0 = Float.max 0. (Float.min x0 (px_w t -. w)) in
  Canvas.fill_style c bg;
  Canvas.round_rect c x0 (Float.round (y -. (hh /. 2.))) w hh (3. *. d);
  Canvas.fill_style c fg;
  Canvas.text_align c t.paint.left;
  Canvas.text_baseline c t.paint.middle;
  Canvas.fill_text c text (x0 +. (6. *. d)) (Float.round y +. (0.5 *. d))

(* A tag on the price axis, and one on the time axis under the plot. *)
let price_tag t ~y text ~bg ~fg = draw_label t ~x:((Model.plot t.model).width +. (4. *. dpr t)) ~y ~align:`Left text ~bg ~fg

let time_tag t ~x i =
  let m = t.model and d = dpr t in
  draw_label t ~x ~y:(plot_bottom_px t +. (t.time_h *. d /. 2.) +. d) ~align:`Center
    (Ticks.format_time ~with_time:(Model.interval m < 86400.) (Model.time_at m i))
    ~bg:t.paint.label_bg ~fg:t.paint.label_text

let segment c x0 y0 x1 y1 =
  Canvas.begin_path c;
  Canvas.move_to c x0 y0;
  Canvas.line_to c x1 y1;
  Canvas.stroke c

let draw_box c fill x0 y0 x1 y1 =
  Canvas.fill_style c fill;
  Canvas.fill_rect c x0 y0 (x1 -. x0) (y1 -. y0);
  Canvas.begin_path c;
  Canvas.rect c x0 y0 (x1 -. x0) (y1 -. y0);
  Canvas.stroke c

(* A Fibonacci level: its line, and "ratio (price)" above its start. *)
let draw_level t ~x0 ~x1 ~y ~level ~price ~index =
  let c = t.ui_ctx and col = t.paint.palette.(index mod Array.length t.paint.palette) in
  Canvas.stroke_style c col;
  segment c x0 y x1 y;
  Canvas.fill_style c col;
  Canvas.fill_text c (Text.fixed 3 level ^ " (" ^ price_fmt t price ^ ")") (x0 +. (4. *. dpr t)) (y -. (7. *. dpr t))

let draw_shape t = function
  | Drawing.Seg (x0, y0, x1, y1) -> segment t.ui_ctx x0 y0 x1 y1
  | Drawing.Box (x0, y0, x1, y1) -> draw_box t.ui_ctx t.cpaint.draw_fill x0 y0 x1 y1
  | Drawing.Band b ->
      Canvas.fill_style t.ui_ctx t.cpaint.bands.(b.index mod Array.length t.paint.palette);
      Canvas.fill_rect t.ui_ctx b.x0 (Float.min b.y0 b.y1) (b.x1 -. b.x0) (Float.abs (b.y1 -. b.y0))
  | Drawing.Level { x0; x1; y; level; price; index } -> draw_level t ~x0 ~x1 ~y ~level ~price ~index

let is_active t (dr : Drawing.t) =
  (match t.selected with Some x -> x == dr | None -> false)
  || match t.placing with Some x -> x == dr | None -> false

let draw_handles t dr =
  let c = t.ui_ctx in
  Array.iter
    (fun (hx, hy) ->
      Canvas.circle c hx hy (4.5 *. dpr t);
      Canvas.fill_style c t.paint.bg;
      Canvas.fill c;
      Canvas.stroke_style c t.paint.line;
      Canvas.stroke c)
    (Drawing.handles t.model dr)

(* Drawings, clipped to the price pane; handles on the active one. *)
let draw_drawings t =
  let c = t.ui_ctx and p = t.paint in
  if match t.drawings with [] -> false | _ -> true then
    Canvas.clipped c (Model.plot t.model) (fun () ->
        Canvas.line_width c (Float.max 1. (dpr t));
        set_font c t Paint.f_axis;
        Canvas.text_align c p.left;
        Canvas.text_baseline c p.middle;
        List.iter
          (fun dr ->
            Canvas.stroke_style c p.line;
            List.iter (draw_shape t) (Drawing.shapes t.model dr);
            if is_active t dr then draw_handles t dr)
          t.drawings)

(* The last bar's direction, or the line's colour. *)
let last_color t =
  match Model.data t.model with
  | Model.Line _ -> t.paint.line
  | Model.Bars b -> if Bars.last_close b >= Bars.open_ b (Model.length t.model - 1) then t.paint.up else t.paint.down

let dashed_hline t ~color ~dash y =
  let c = t.ui_ctx in
  Canvas.stroke_style c color;
  Canvas.line_width c (dpr t);
  Canvas.set_dash c dash;
  Canvas.begin_path c;
  Canvas.hline c 0. (Model.plot t.model).width y;
  Canvas.stroke c;
  Canvas.set_dash c t.paint.no_dash

(* The last value's dashed line and its tag. *)
let draw_last_value t =
  let m = t.model in
  let last = Model.last_value m and pr = Model.plot m in
  let y = View.py (Model.view m) pr (Model.to_y m last) in
  if y >= 0. && y <= pr.height then begin
    let tag = last_color t in
    let line = match Model.data m with Model.Line _ -> t.cpaint.line_dim | Model.Bars _ -> tag in
    dashed_hline t ~color:line ~dash:t.cpaint.dash_last y;
    price_tag t ~y (price_text t last) ~bg:tag ~fg:t.paint.white
  end

(* The scale toggles in the corner under the price axis, the active ones
   on a tag. *)
let draw_toggle t k label ~x ~y ~w ~h =
  let c = t.ui_ctx and p = t.paint and d = dpr t in
  if corner_on t k then begin
    Canvas.fill_style c p.label_bg;
    Canvas.round_rect c (x +. (2. *. d)) (y +. (5. *. d)) (w -. (4. *. d)) (h -. (10. *. d)) (3. *. d);
    Canvas.fill_style c p.label_text
  end
  else Canvas.fill_style c p.text;
  Canvas.fill_text c label (Float.round (x +. (w /. 2.))) (Float.round (y +. (h /. 2.)))

let draw_corner t =
  let w = t.axis_w *. dpr t /. 3. and h = t.time_h *. dpr t in
  let y = plot_bottom_px t +. 1. and right = (Model.plot t.model).width in
  set_font t.ui_ctx t Paint.f_axis;
  Canvas.text_align t.ui_ctx t.paint.center;
  Canvas.text_baseline t.ui_ctx t.paint.middle;
  Array.iteri (fun k label -> draw_toggle t k label ~x:(right +. (float_of_int k *. w)) ~y ~w ~h) corner_labels

(* Dashed crosshair lines: vertical at [x] through every pane if [x] is in
   the plot, horizontal at [y] if given. *)
let crosshair_lines t ~x ~y =
  let c = t.ui_ctx and pr = Model.plot t.model in
  Canvas.stroke_style c t.paint.crosshair;
  Canvas.line_width c (dpr t);
  Canvas.set_dash c t.cpaint.dash_cross;
  Canvas.begin_path c;
  if x >= 0. && x <= pr.width then Canvas.vline c x 0. (plot_bottom_px t);
  if not (Float.is_nan y) then Canvas.hline c 0. pr.width y;
  Canvas.stroke c;
  Canvas.set_dash c t.paint.no_dash

(* The bar holding another chart's crosshair time, or -1. *)
let sync_index t =
  let m = t.model in
  let x = Model.x_of_time m t.sync_time in
  let i = match Model.data m with Model.Bars _ -> int_of_float (Float.floor x) | Model.Line _ -> Model.nearest m x in
  if (not (Float.is_nan x)) && i >= 0 && i < Model.length m then i else -1

let draw_sync t i =
  let x = View.px (Model.view t.model) (Model.plot t.model) (Model.x_at t.model i) in
  if x >= 0. && x <= (Model.plot t.model).width then begin
    crosshair_lines t ~x ~y:nan;
    time_tag t ~x i
  end

(* What the price axis tag says at [y]: the price, volume, or the value on
   the pane under it; "" for none. *)
let axis_text t y =
  let m = t.model in
  let pr = Model.plot m and vol = Model.volume_plot m in
  let within (r : View.rect) = y >= r.top && y <= r.top +. r.height && r.height > 0. in
  let on_pane = function Some (p : Pane.t) when within p.rect -> Some p | _ -> None in
  let pane_value (p : Pane.t) = Ticks.format_number ~decimals:(Pane.label_decimals p) (View.y_of_px p.yv p.rect y) in
  if within pr then price_text t (Model.of_y m (View.y_of_px (Model.view m) pr y))
  else if within vol then Text.compact (Candles.volume_top (Model.candles m) *. (vol.top +. vol.height -. y) /. vol.height)
  else
    match List.find_map (fun st -> on_pane st.pane) t.studies with
    | Some p -> pane_value p
    | None -> ( match List.find_map (fun k -> on_pane k.tpane) t.tracks with Some p -> pane_value p | None -> "")

(* A dot on a line chart's value at [x]. *)
let draw_hover_dot t i ~x =
  let c = t.ui_ctx and m = t.model and d = dpr t in
  match Model.data m with
  | Model.Line sr ->
      let pr = Model.plot m in
      let y = View.py (Model.view m) pr (Model.to_y m (Series.y sr i)) in
      if x >= 0. && x <= pr.width && y >= 0. && y <= pr.height then begin
        Canvas.circle c x y (4.5 *. d);
        Canvas.fill_style c t.paint.line;
        Canvas.fill c;
        Canvas.line_width c (2. *. d);
        Canvas.stroke_style c t.paint.bg;
        Canvas.stroke c
      end
  | Model.Bars _ -> ()

(* The crosshair at the pointer, snapped to the middle of the candle under
   it; returns that bar. *)
let draw_hover t =
  let m = t.model and p = t.paint in
  let v = Model.view m and pr = Model.plot m in
  let i = Model.nearest m (View.x_of_px v pr (px_of_css t (Pointer.x t.ptr))) in
  let first = group_first t i in
  t.hover_time <- Model.time_at m first;
  let x = View.px v pr ((Model.x_at m first +. Model.x_at m (group_last t i)) /. 2.) in
  let y = px_of_css t (Pointer.y t.ptr) in
  crosshair_lines t ~x ~y;
  draw_hover_dot t i ~x;
  let text = axis_text t y in
  if text <> "" then price_tag t ~y text ~bg:p.label_bg ~fg:p.label_text;
  if x >= 0. && x <= pr.width then time_tag t ~x first;
  i

(* Draw [text] at x in the current font and return the x after it plus [gap]. *)
let legend_text t ~slot ~gap x y text =
  Canvas.halo_text t.ui_ctx ~halo:t.paint.bg ~width:(4.5 *. dpr t) text x y;
  x +. measure t.ui_measure t.ui_ctx slot text +. gap

let value_text ~decimals v = if Float.is_nan v then "–" else Ticks.format_number ~decimals v

(* "NAME  v1  v2 ..." for a study at bar [i], each value in its line colour. *)
let study_legend t st ~x ~y ~i ~decimals =
  let c = t.ui_ctx and p = t.paint and d = dpr t in
  set_font c t Paint.f_value;
  Canvas.fill_style c p.text;
  let x = ref (legend_text t ~slot:Paint.f_value ~gap:(8. *. d) x y (Indicator.name st.ind)) in
  Array.iteri
    (fun k style ->
      let v = if i >= 0 then Indicator.value st.ind k i else nan in
      Canvas.fill_style c
        (match style with
        | Indicator.Line -> p.palette.(output_color t st k)
        | Indicator.Histogram -> if v >= 0. then p.up else p.down);
      x := legend_text t ~slot:Paint.f_value ~gap:(7. *. d) !x y (value_text ~decimals v))
    (Indicator.styles st.ind)

(* "NAME  value" for a track at bar [i]: the last point up to the bar's
   end (for dots, only one inside the bar). *)
let track_legend t k ~x ~y ~i ~decimals =
  let c = t.ui_ctx and p = t.paint in
  set_font c t Paint.f_value;
  Canvas.fill_style c p.text;
  let x = legend_text t ~slot:Paint.f_value ~gap:(8. *. dpr t) x y (Track.name k.tr) in
  let pts = Track.placed k.tr in
  let j = Series.upper_bound pts (Float_u.of_float (float_of_int i +. 0.5)) 0 (Series.length pts) - 1 in
  let dots = match Track.style k.tr with Track.Buys | Track.Sells -> true | Track.Line | Track.Step -> false in
  let v = if j >= 0 && ((not dots) || Series.x pts j >= float_of_int i -. 0.5) then Series.y pts j else nan in
  Canvas.fill_style c
    (match Track.style k.tr with
    | Track.Buys -> p.up
    | Track.Sells -> p.down
    | Track.Line | Track.Step -> p.palette.(k.tcolor mod Array.length p.palette));
  ignore (legend_text t ~slot:Paint.f_value ~gap:0. x y (value_text ~decimals v))

(* "+chg (+pct%)" coloured by its sign. *)
let legend_change t x y chg base =
  let pct = if base <> 0. then 100. *. chg /. base else 0. and sign = if chg >= 0. then "+" else "" in
  Canvas.fill_style t.ui_ctx (if chg >= 0. then t.paint.up else t.paint.down);
  ignore (legend_text t ~slot:Paint.f_value ~gap:0. x y (sign ^ price_fmt t chg ^ " (" ^ sign ^ Text.fixed 2 pct ^ "%)"))

(* "O 1.23"-style: the label plain, the value in [col]. *)
let legend_field t x y label value col =
  let d = dpr t in
  Canvas.fill_style t.ui_ctx t.paint.text;
  let x = legend_text t ~slot:Paint.f_value ~gap:(3. *. d) x y label in
  Canvas.fill_style t.ui_ctx col;
  legend_text t ~slot:Paint.f_value ~gap:(9. *. d) x y (price_fmt t value)

let candle_color t i =
  let o = Model.candles t.model in
  if Candles.group_close o i >= Candles.group_open o i then t.paint.up else t.paint.down

(* OHLC of the candle holding bar [i] and its change from the one before. *)
let bars_legend t b ~x ~y i =
  let o = Model.candles t.model and col = candle_color t i and first = group_first t i in
  let op = Candles.group_open o i and cl = Candles.group_close o i in
  let x = legend_field t x y "O" op col in
  let x = legend_field t x y "H" (Candles.group_high o i) col in
  let x = legend_field t x y "L" (Candles.group_low o i) col in
  let x = legend_field t x y "C" cl col in
  let prev = if first > 0 then Bars.close b (first - 1) else op in
  legend_change t x y (cl -. prev) prev

(* A line's value at [i] and its change since the first visible point. *)
let line_legend t sr ~x ~y i =
  let n = Model.length t.model in
  let i0 = Int.min (n - 1) (Series.lower_bound sr (Float_u.of_float (Model.view t.model).x0) 0 n) in
  let v = Series.y sr i and v0 = Series.y sr i0 in
  let x = legend_text t ~slot:Paint.f_value ~gap:(8. *. dpr t) x y (price_fmt t v) in
  legend_change t x y (v -. v0) v0

(* Overlays one row each under the price legend; pane studies and tracks
   at the top of their pane when it is tall enough. *)
let overlay_legends t i ~y =
  let d = dpr t and row = ref 1 in
  let place pane draw =
    match pane with
    | None ->
        draw ~y:(y +. (float_of_int !row *. 18. *. d)) ~decimals:t.price_dec;
        incr row
    | Some (p : Pane.t) -> if p.rect.height > 24. *. d then draw ~y:(p.rect.top +. (12. *. d)) ~decimals:(Pane.label_decimals p)
  in
  List.iter (fun st -> place st.pane (study_legend t st ~x:(14. *. d) ~i)) t.studies;
  if tracks_on t then List.iter (fun k -> place k.tpane (track_legend t k ~x:(14. *. d) ~i)) t.tracks

let volume_legend t i =
  let vol = Model.volume_plot t.model and d = dpr t in
  if vol.height > 20. *. d then begin
    let y = vol.top +. (12. *. d) in
    Canvas.fill_style t.ui_ctx t.paint.text;
    let x = legend_text t ~slot:Paint.f_value ~gap:(5. *. d) (14. *. d) y "Vol" in
    Canvas.fill_style t.ui_ctx (candle_color t i);
    ignore (legend_text t ~slot:Paint.f_value ~gap:0. x y (Text.compact (Candles.group_volume (Model.candles t.model) i)))
  end

(* Name and values at bar [i], then each overlay's and the volume's. *)
let draw_legend t i =
  let c = t.ui_ctx and d = dpr t in
  let y = 18. *. d in
  Canvas.text_baseline c t.paint.middle;
  Canvas.text_align c t.paint.left;
  set_font c t Paint.f_name;
  Canvas.fill_style c t.paint.text_strong;
  let x = legend_text t ~slot:Paint.f_name ~gap:(10. *. d) (14. *. d) y t.name in
  set_font c t Paint.f_value;
  match Model.data t.model with
  | Model.Line sr -> line_legend t sr ~x ~y i
  | Model.Bars b ->
      bars_legend t b ~x ~y i;
      overlay_legends t i ~y;
      volume_legend t i

let notify_hover t i =
  if i <> t.last_hover then begin
    t.last_hover <- i;
    t.on_hover i
  end

(* The crosshair follows the pointer over the plot, or else another
   chart's time; the legend shows that bar, or the last. *)
let draw_ui t =
  let m = t.model in
  Canvas.clear t.ui_ctx (px_w t) (px_h t);
  if Model.has_data m then begin
    draw_last_value t;
    draw_drawings t;
    draw_corner t;
    let pointing = match t.drag with No_drag | Pan _ -> Pointer.hover t.ptr | _ -> false in
    let synced = if pointing then -1 else sync_index t in
    if not pointing then t.hover_time <- nan;
    if synced >= 0 then draw_sync t synced;
    let hovered = if pointing then draw_hover t else -1 in
    notify_hover t hovered;
    draw_legend t (if hovered >= 0 then hovered else if synced >= 0 then synced else Model.length m - 1)
  end

(* ---- Frame ---- *)

(* Inertia after a flick: true while still moving. *)
let coast t ts =
  let moving = Pointer.coasting t.ptr in
  let dx = Pointer.coast t.ptr ts in
  if moving then Model.pan_px t.model (dx *. dpr t);
  moving

let timed st f t =
  let t0 = Jsx.now () in
  f t;
  Frame_stats.add st (Jsx.now () -. t0)

let redraw t ~geom ~ui =
  let st = t.stats in
  if geom then begin
    timed st.geom update_geometry t;
    timed st.series draw_series t;
    timed st.axes draw_bg t
  end;
  if geom || ui then timed st.overlay draw_ui t

(* After a geometry frame: tell [on_view] if the visible range moved,
   unless [set_time_range] moved it. *)
let notify_view t =
  let v = Model.view t.model in
  if v.x0 <> t.seen_x0 || v.x1 <> t.seen_x1 then begin
    t.seen_x0 <- v.x0;
    t.seen_x1 <- v.x1;
    if t.quiet_view then t.quiet_view <- false else t.on_view ()
  end

(* Every gap counts during continuous animation; otherwise idle gaps don't. *)
let record_frame t ts ~start =
  Frame_stats.add t.stats.work (Jsx.now () -. start);
  if t.prev_frame > 0. && (t.animating || ts -. t.prev_frame < 100.) then
    Frame_stats.add t.stats.interval (ts -. t.prev_frame);
  t.prev_frame <- ts

let frame t ts dirty =
  let start = Jsx.now () in
  let moving = coast t ts in
  let keep = moving || Frame.driving t.fr in
  let geom = moving || dirty land dirty_geom <> 0 and ui = dirty land dirty_ui <> 0 in
  redraw t ~geom ~ui;
  if geom then notify_view t;
  if geom || ui || keep then record_frame t ts ~start;
  t.animating <- keep;
  moving

(* ---- Layout and renderer ---- *)

let layout t =
  if Surface.layout t.surface then restyle t;
  refresh t

let reset_stats t =
  let s = t.stats in
  List.iter Frame_stats.clear [ s.work; s.geom; s.series; s.axes; s.overlay; s.interval ]

(* WebGPU starts asynchronously, on a fresh canvas swapped in when ready;
   it falls back to Canvas 2D when unavailable. A device that is lost
   later (driver reset, GPU unplugged) is requested again the same way. *)
let rec install t cv backend kind ~on_ready =
  (match t.backend with Gpu (g, _) -> Gpu.destroy g | _ -> ());
  Surface.replace t.surface layer_series cv;
  t.backend <- backend;
  t.kind <- kind;
  (match backend with Gpu (g, _) -> Gpu.on_lost g (fun () -> set_renderer ~on_ready t Webgpu) | _ -> ());
  reset_stats t;
  invalidate t;
  on_ready kind

(* Only the latest call installs: an earlier one still waiting for its
   device, or one that resolves after [destroy], frees what it made. *)
and set_renderer ?(on_ready = fun (_ : renderer_kind) -> ()) t kind =
  t.renderer_gen <- t.renderer_gen + 1;
  let gen = t.renderer_gen in
  let cv = Surface.new_layer () in
  Jsx.style cv "pointerEvents" "none";
  let canvas2d () = let c = Canvas.get cv in install t cv (C2d (c, c2d_pass t c)) Canvas2d ~on_ready in
  match kind with
  | Canvas2d -> canvas2d ()
  | Webgpu ->
      Gpu.create cv (fun r ->
          match r with
          | Ok g when gen <> t.renderer_gen -> Gpu.destroy g
          | Error _ when gen <> t.renderer_gen -> ()
          | Ok g -> install t cv (Gpu (g, gpu_pass t g)) Webgpu ~on_ready
          | Error e ->
              Jsx.log (Jsx.str ("tradecaml: WebGPU unavailable (" ^ e ^ "), using Canvas 2D"));
              canvas2d ())

(* ---- Drawing tools ---- *)

let in_price t y_css =
  let pr = Model.plot t.model and y = px_of_css t y_css in
  y >= pr.top && y <= pr.top +. pr.height

let drawing_hit t x y = Drawing.hit t.model t.drawings ~x:(px_of_css t x) ~y:(px_of_css t y) ~tol:(5. *. dpr t)
let point_at t x y = Drawing.point t.model ~x:(px_of_css t x) ~y:(px_of_css t y) ~magnet:t.magnet

let end_tool t =
  t.tool <- None;
  t.placing <- None;
  t.on_tool None;
  t.on_drawings ()

(* A click in the price pane with a tool armed: first anchor, or the
   second for a drawing being placed. *)
let place t x y =
  t.drawn_at <- Jsx.now ();
  match (t.placing, t.tool) with
  | Some d, _ ->
      Drawing.set d.b (point_at t x y);
      end_tool t
  | None, Some kind ->
      let p = point_at t x y in
      let d = Drawing.create kind ~time:p.time ~price:p.price in
      t.drawings <- t.drawings @ [ d ];
      t.selected <- Some d;
      if Drawing.anchors kind = 1 then end_tool t else t.placing <- Some d
  | None, None -> ()

let remove_drawing t d =
  t.drawings <- List.filter (fun x -> x != d) t.drawings;
  (match t.selected with Some x when x == d -> t.selected <- None | _ -> ());
  t.on_drawings ()

(* ---- Input ---- *)

(* What the pointer (CSS px) is over. Separators are 3 px either side of
   the line under each pane but the last. *)
let region t x y =
  let sep = Pane.separator_at t.panes ~y:(px_of_css t y) ~tol:(3. *. dpr t) in
  let pr = Model.plot t.model in
  if y > plot_bottom_css t && x > plot_right_css t then
    `Corner (Int.max 0 (Int.min 2 (int_of_float ((x -. plot_right_css t) /. (t.axis_w /. 3.)))))
  else if y > plot_bottom_css t then `Time_axis
  else if sep >= 0 then `Separator sep
  else if x > plot_right_css t then if px_of_css t y <= pr.top +. pr.height then `Price_axis else `Other_axis
  else `Plot

let in_plot = function `Plot -> true | _ -> false

let toggle_corner t k =
  let m = t.model in
  (match k with
  | 0 -> Model.set_scale m (match Model.scale m with Model.Percent -> Model.Linear | _ -> Model.Percent)
  | 1 -> Model.set_scale m (match Model.scale m with Model.Log -> Model.Linear | _ -> Model.Log)
  | _ -> Model.set_autoscale m (not (Model.autoscale m)));
  refresh t

let set_cursor t c = Jsx.style (ui_layer t) "cursor" c

(* The default view: the latest bars at a readable width, or all of a line. *)
let reset_view t = Model.show_last t.model t.default_bars

(* A press on the plot grabs a drawing (a handle, or the whole of it) or
   starts a pan. *)
let press_plot t x y =
  match if in_price t y then drawing_hit t x y else None with
  | Some h ->
      let d, handle = match h with Drawing.Handle (d, k) -> (d, k) | Drawing.Body d -> (d, -1) in
      t.selected <- Some d;
      t.drawn_at <- Jsx.now ();
      t.drag <- Move { d; handle; a0 = Drawing.copy d.a; b0 = Drawing.copy d.b; sx = px_of_css t x; sy = px_of_css t y }
  | None ->
      t.selected <- None;
      t.drag <- Pan { lx = x; ly = y };
      set_cursor t "grabbing"

let press t x y =
  Pointer.press t.ptr x y;
  (match region t x y with
  | `Plot when in_price t y && (Option.is_some t.tool || Option.is_some t.placing) -> place t x y
  | `Plot -> press_plot t x y
  | `Price_axis -> t.drag <- Scale_y { ly = y }
  | `Other_axis -> ()
  | `Corner k -> toggle_corner t k
  | `Separator k -> t.drag <- Resize { above = k; ly = y }
  | `Time_axis -> t.drag <- Scale_x { lx = x });
  refresh_ui t

let cursor_for t r y x =
  match r with
  | `Plot -> if Option.is_none t.tool && in_price t y && Option.is_some (drawing_hit t x y) then "pointer" else "crosshair"
  | `Price_axis -> "ns-resize"
  | `Time_axis -> "ew-resize"
  | `Separator _ -> "row-resize"
  | `Other_axis -> "default"
  | `Corner _ -> "pointer"

(* No button down: hover, the cursor, and the drawing being placed. *)
let hover_at t x y =
  let r = region t x y in
  Pointer.set_hover t.ptr (in_plot r);
  (match t.placing with Some d -> Drawing.set d.b (point_at t x y) | None -> ());
  set_cursor t (cursor_for t r y x)

(* Move a whole drawing by the pointer's travel since the drag began. *)
let translate_drawing t mv x y =
  match mv with
  | Move mv ->
      let v = Model.view t.model and pr = Model.plot t.model in
      Drawing.translate t.model mv.d ~a0:mv.a0 ~b0:mv.b0
        ~dx:(View.x_of_px v pr (px_of_css t x) -. View.x_of_px v pr mv.sx)
        ~dy:(View.y_of_px v pr (px_of_css t y) -. View.y_of_px v pr mv.sy)
  | _ -> ()

(* Each drag moves by the pointer's travel since the last event, in device px. *)
let pan t x y ~lx ~ly =
  let m = t.model and d = dpr t in
  Pointer.record t.ptr x;
  Model.pan_px m ((x -. lx) *. d);
  if not (Model.autoscale m) then Model.pan_y_px m ((y -. ly) *. d)

let resize_panes t ~above dy =
  Pane.resize t.panes ~above (dy *. dpr t) ~min_h:(24. *. dpr t)

(* Dragging an axis zooms it exponentially, so the same travel is the same
   factor at any zoom. *)
let scale_y t dy = Model.zoom_y_at t.model ~py:((Model.plot t.model).height /. 2.) ~factor:(exp (dy *. 0.006))
let scale_x t dx = Model.zoom_x_at t.model ~px:(Model.plot t.model).width ~factor:(exp (-.dx *. 0.005))

let drag_to t x y =
  match t.drag with
  | No_drag -> hover_at t x y
  | Move mv when mv.handle >= 0 -> Drawing.set (if mv.handle = 0 then mv.d.a else mv.d.b) (point_at t x y)
  | Move _ as mv -> translate_drawing t mv x y
  | Resize r -> resize_panes t ~above:r.above (y -. r.ly); r.ly <- y; Frame.mark t.fr dirty_geom
  | Pan p -> pan t x y ~lx:p.lx ~ly:p.ly; p.lx <- x; p.ly <- y; Frame.mark t.fr dirty_geom
  | Scale_y s -> scale_y t (y -. s.ly); s.ly <- y; Frame.mark t.fr dirty_geom
  | Scale_x s -> scale_x t (x -. s.lx); s.lx <- x; Frame.mark t.fr dirty_geom

let release t x y =
  (match t.drag with Pan _ -> Pointer.release t.ptr | Move _ -> t.on_drawings () | _ -> ());
  t.drag <- No_drag;
  Pointer.set_hover t.ptr (in_plot (region t x y));
  set_cursor t (if Pointer.hover t.ptr then "crosshair" else "default");
  refresh_ui t

(* Ctrl-wheel and pinch zoom fast, a horizontal swipe pans, the wheel zooms. *)
let wheel t e x =
  let dx, dy = Pointer.wheel_delta e ~page:(Surface.height t.surface) in
  let d = dpr t in
  Pointer.stop t.ptr;
  if Jsx.to_bool (Jsx.get e "ctrlKey") then Model.zoom_x_at t.model ~px:(x *. d) ~factor:(exp (dy *. 0.012))
  else if Float.abs dx > Float.abs dy then Model.pan_px t.model (-.dx *. d)
  else Model.zoom_x_at t.model ~px:(x *. d) ~factor:(exp (dy *. 0.0022));
  refresh t

(* Not when the clicks were drawing: placing two points quickly or grabbing
   a drawing would otherwise reset the view. *)
let double_click t x y =
  let drawing = Jsx.now () -. t.drawn_at < 600. || Option.is_some t.tool in
  (match region t x y with
  | `Price_axis -> Model.set_autoscale t.model true
  | `Corner _ -> ()
  | _ -> if not drawing then reset_view t);
  invalidate t

let escape t =
  (match t.placing with Some d -> remove_drawing t d | None -> ());
  if Option.is_some t.tool then end_tool t;
  t.selected <- None;
  Frame.mark t.fr dirty_ui

(* Arrows pan and zoom, Home resets, Delete removes the selected drawing,
   Escape cancels the tool. *)
let key t k =
  let m = t.model and w = (Model.plot t.model).width in
  let handled =
    match k with
    | "ArrowLeft" -> Model.pan_px m (w *. 0.1); true
    | "ArrowRight" -> Model.pan_px m (-.w *. 0.1); true
    | "ArrowUp" | "+" | "=" -> Model.zoom_x_at m ~px:w ~factor:0.8; true
    | "ArrowDown" | "-" -> Model.zoom_x_at m ~px:w ~factor:1.25; true
    | "Home" | "0" -> reset_view t; true
    | "Delete" | "Backspace" -> (
        match t.selected with Some d -> remove_drawing t d; Frame.mark t.fr dirty_ui; true | None -> false)
    | "Escape" -> escape t; true
    | _ -> false
  in
  if handled then invalidate t;
  handled

let install_input t =
  let ui = ui_layer t in
  let at f e = let x, y = Pointer.pos ui e in f x y in
  Jsx.listen ui "pointerdown" (fun e ->
      ignore (Jsx.call ui "setPointerCapture" [| Jsx.get e "pointerId" |]);
      at (press t) e);
  Jsx.listen ui "pointermove" (at (fun x y ->
      Pointer.move t.ptr x y;
      drag_to t x y;
      refresh_ui t));
  Jsx.listen ui "pointerup" (at (release t));
  Jsx.listen ui "pointercancel" (at (release t));
  Jsx.listen ui "pointerleave" (fun _ ->
      if match t.drag with No_drag -> true | _ -> false then begin
        Pointer.set_hover t.ptr false;
        refresh_ui t
      end);
  Jsx.listen ~passive:false ui "wheel" (fun e ->
      ignore (Jsx.call e "preventDefault" [||]);
      wheel t e (fst (Pointer.pos ui e)));
  Jsx.listen ui "dblclick" (at (double_click t));
  Pointer.on_key (Surface.root t.surface) (key t);
  Surface.on_resize t.surface (fun () -> layout t)

(* ---- Public API ---- *)

(* Merged candle levels cost ~10 ms per million bars to build; do it while
   idle so the first zoom-out doesn't stutter. *)
let warm_later t =
  match Model.data t.model with
  | Model.Bars b when Bars.length b > 50_000 ->
      ignore
        (Jsx.call Jsx.window "setTimeout"
           [| Jsx.fn0 (fun () ->
                  match Model.data t.model with
                  | Model.Bars b' when b' == b -> Candles.warm b (Model.candles t.model)
                  | _ -> ());
              Jsx.int 0 |])
  | _ -> ()

let make ?(theme = Theme.dark) ?(renderer = Webgpu) ?(name = "") ?on_ready ~default_bars ~parent data =
  let surface = Surface.create ~min_css:50. ~parent 3 in
  let mk () = Frame_stats.create 1200 in
  let model = Model.create_data data in
  let t =
    {
      surface; bg_ctx = Canvas.get (Surface.layer surface layer_bg); backend = Pending; kind = renderer; renderer_gen = 0;
      ui_ctx = Canvas.get (Surface.layer surface layer_ui); model; source = model;
      brick_model = Model.create_data (Model.Bars (Bars.create ())); bricks = None; brick_src = Bars.create ();
      theme; paint = Paint.make theme 1.; cpaint = Chart_paint.make theme 1.; name; on_hover = ignore;
      last_hover = -1; sync_time = nan; hover_time = nan; on_view = ignore; seen_x0 = nan; seen_x1 = nan;
      quiet_view = false; bg_measure = Canvas.measure_cache (); ui_measure = Canvas.measure_cache ();
      axis_w = 64.; time_h = 28.; price_dec = 2; fr = Frame.create (); animating = false;
      ptr = Pointer.create (); drag = No_drag;
      stats = { work = mk (); geom = mk (); series = mk (); axes = mk (); overlay = mk (); interval = mk () };
      prev_frame = 0.; default_bars;
      price_pane = Pane.create ~rect:(Model.plot model) ~yv:(Model.view model) 1.;
      volume_pane = Pane.create ~rect:(Model.volume_plot model) 0.22; panes = [||];
      studies = []; tracks = []; all_plot = View.rect (); track_dots = false; next_color = 0;
      drawings = []; selected = None; tool = None; placing = None; magnet = false;
      on_tool = ignore; on_drawings = ignore; drawn_at = neg_infinity; session = None; on_feed = ignore;
      chart_style = Style.Candles; vp = false; profile = Profile.out (); sessions = Sessions.out ();
      markers = Float.Array.create 1024; n_markers = 0; book = None; trades = Trades.create (); footprint = Footprint.create (); fp_on = false;
      bubbles = Float.Array.create 1024; n_bubbles = 0; ladder = Float.Array.create 1024; n_ladder = 0;
      heat_level = 0; heat_image = Jsx.el "canvas"; derived = Style.derived (); main_lod = Lod.out ();
    }
  in
  repane t;
  Frame.set_draw t.fr (frame t);
  layout t;
  reset_view t;
  install_input t;
  set_renderer ?on_ready t renderer;
  warm_later t;
  t

let create ?theme ?renderer ?name ?on_ready ~parent series =
  make ?theme ?renderer ?name ?on_ready ~default_bars:0 ~parent (Model.Line series)

let create_candles ?theme ?renderer ?name ?on_ready ?(visible_bars = 150) ~parent bars =
  make ?theme ?renderer ?name ?on_ready ~default_bars:visible_bars ~parent (Model.Bars bars)

let disconnect t =
  Option.iter Feed.close t.session;
  t.session <- None

let destroy t =
  disconnect t;
  t.renderer_gen <- t.renderer_gen + 1;
  (match t.backend with Gpu (g, _) -> Gpu.destroy g | _ -> ());
  t.backend <- Pending;
  Frame.cancel t.fr;
  Surface.destroy t.surface

let model t = t.model
let source t = t.source
let kind t = t.kind
let theme t = t.theme
let stats t = t.stats

let set_theme t th =
  t.theme <- th;
  restyle t;
  refresh t

let set_name t name =
  t.name <- name;
  refresh_ui t

let set_on_hover t f = t.on_hover <- f
let set_on_view t f = t.on_view <- f
let hover_time t = t.hover_time

let time_range t =
  let m = t.model in
  let v = Model.view m in
  (Model.time_of_x m v.x0, Model.time_of_x m v.x1)

let set_time_range t ~from ~until =
  let m = t.model in
  if Model.has_data m then begin
    let v = Model.view m in
    v.x0 <- Model.x_of_time m from;
    v.x1 <- Model.x_of_time m until;
    t.quiet_view <- true;
    invalidate t
  end

let set_sync_time t time =
  if not (Float.equal time t.sync_time) then begin
    t.sync_time <- time;
    refresh_ui t
  end

let data_changed t ~prev_last_x =
  Model.follow_from t.source ~prev_last_x;
  refresh t

let set_series t s =
  Model.set_series t.source s;
  repane t;
  refresh t

let clear_market t =
  (match t.backend with Gpu (g, _) -> Gpu.forget_book g | _ -> ());
  t.trades <- Trades.create ();
  t.footprint <- Footprint.create ();
  t.book <- None

let source_bars t = Model.bars t.source

let set_trades ?tick t tape =
  let fp = match tick with None -> t.footprint | Some tick -> Footprint.create ~tick () in
  Footprint.record fp (source_bars t) tape;
  t.footprint <- fp;
  t.trades <- tape;
  refresh t

let book t = t.book

let set_book t book =
  if Book.bars book != source_bars t then invalid_arg "Chart.set_book";
  t.book <- Some book;
  refresh t

let set_bars t b =
  disconnect t;
  clear_market t;
  Model.set_data t.source (Model.Bars b);
  repane t;
  reset_view t;
  warm_later t;
  refresh t

let append_bar t ~time ~open_ ~high ~low ~close ~volume =
  Model.append_bar t.source ~time ~open_ ~high ~low ~close ~volume;
  refresh t

(* Venues can report a trade a moment late. It counts from the last one's time. *)
let[@zero_alloc] on_trade t ~side ~time ~price ~volume =
  let b = source_bars t and n = Trades.length t.trades in
  let time = if n = 0 then time else Float.max time (Trades.time t.trades (n - 1)) in
  if n = 0 then Footprint.record t.footprint b t.trades;
  Footprint.check_trade t.footprint b ~price ~size:volume;
  Trades.append t.trades ~time ~price ~size:volume ~side

let tick ?(side = Trades.Unknown) t ~price ~volume =
  on_trade t ~time:(Bars.last_time (source_bars t)) ~price ~volume ~side;
  Model.tick t.source ~price ~volume;
  refresh t

let reset t =
  reset_view t;
  invalidate t

(* ---- Data feed ---- *)

let connect t feed ~symbol ~interval =
  if not (is_bars t) then invalid_arg "Chart.connect: feeds need a candle chart";
  disconnect t;
  let s = Feed.session ~on_trade:(on_trade t) feed t.source in
  Feed.set_on_event s (fun ev ->
      (match ev with
      | Feed.Loading -> ()
      | Feed.Loaded ->
          clear_market t;
          t.name <- Feed.symbol s ^ " · " ^ Interval.label (Feed.interval s);
          t.selected <- None;
          reset_view t;
          warm_later t
      | Feed.Prepended _ | Feed.Live -> ());
      refresh t;
      t.on_feed ev);
  t.session <- Some s;
  Feed.load s ~symbol ~interval

let reload t f =
  match t.session with
  | Some s -> f s
  | None -> invalid_arg "Chart: no feed connected"

let set_symbol ?interval t symbol =
  reload t (fun s -> Feed.load s ~symbol ~interval:(Option.value interval ~default:(Feed.interval s)))

let set_interval t interval = reload t (fun s -> Feed.load s ~symbol:(Feed.symbol s) ~interval)
let session t = t.session
let set_on_feed_event t f = t.on_feed <- f

(* ---- Indicators ---- *)

let add_indicator t spec =
  if not (is_bars t) then invalid_arg "Chart.add_indicator: indicators need a candle chart";
  let ind = Indicator.create spec in
  let n_out = Array.length (Indicator.output_names ind) in
  let st =
    { ind; color = t.next_color; lods = Array.init n_out (fun _ -> Lod.out ()); hist = Histogram.out ();
      pane = (if Indicator.overlay ind then None else Some (Pane.create 0.3)) }
  in
  t.next_color <- t.next_color + n_out;
  t.studies <- t.studies @ [ st ];
  repane t;
  refresh t;
  ind

let remove_indicator t ind =
  t.studies <- List.filter (fun st -> st.ind != ind) t.studies;
  repane t;
  refresh t

let indicators t = List.map (fun st -> st.ind) t.studies

(* ---- Tracks ---- *)

let add_track t tr =
  if not (is_bars t) then invalid_arg "Chart.add_track: tracks need a candle chart";
  if not (List.exists (fun k -> k.tr == tr) t.tracks) then begin
    let k = { tr; tcolor = t.next_color; tpane = (if Track.overlay tr then None else Some (Pane.create 0.3)) } in
    t.next_color <- t.next_color + 1;
    t.tracks <- t.tracks @ [ k ];
    repane t;
    refresh t
  end

let remove_track t tr =
  t.tracks <- List.filter (fun k -> k.tr != tr) t.tracks;
  repane t;
  refresh t

let tracks t = List.map (fun k -> k.tr) t.tracks

(* ---- Drawings ---- *)

let set_tool t k =
  (match t.placing with Some d -> remove_drawing t d | None -> ());
  t.placing <- None;
  t.tool <- k;
  t.selected <- None;
  refresh_ui t

let tool t = t.tool
let set_magnet t b = t.magnet <- b
let magnet t = t.magnet
let drawings t = t.drawings

let set_drawings t ds =
  t.drawings <- ds;
  t.selected <- None;
  t.placing <- None;
  refresh_ui t

let set_on_tool t f = t.on_tool <- f
let set_on_drawings_change t f = t.on_drawings <- f

(* ---- Bar style ---- *)

let chart_style t = t.chart_style

let set_chart_style t s =
  if not (is_bars t) then invalid_arg "Chart.set_chart_style: styles are for candle charts";
  t.chart_style <- s;
  Model.set_autoscale t.model true;
  refresh t

(* ---- Price scale ---- *)

let volume_profile t = t.vp

let set_volume_profile t on =
  if not (is_bars t) then invalid_arg "Chart.set_volume_profile: candle charts only";
  t.vp <- on;
  invalidate t

let scale t = Model.scale t.model

let set_scale t s =
  Model.set_scale t.model s;
  refresh t

let append t x y =
  Model.append t.source x y;
  refresh t

let set_last t y =
  Model.set_last t.source y;
  refresh t

let fit t =
  Model.fit t.model;
  invalidate t

let add_driver t f = Frame.add_driver t.fr (fun ts -> f t ts)
let render_now t = Frame.draw_now t.fr (Jsx.now ())

let set_pointer t ~x ~y ~hover =
  Pointer.move t.ptr x y;
  Pointer.set_hover t.ptr hover;
  refresh_ui t

let plot_size_css t = (plot_right_css t, plot_bottom_css t)
