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
   beyond the labels themselves. *)

open Tradecaml

type renderer_kind = Webgpu | Canvas2d

let renderer_name = function Webgpu -> "WebGPU" | Canvas2d -> "Canvas 2D"

type backend = Gpu of Gpu.t | C2d of C2d.t | Pending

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

(* Font slots for the measure cache. *)
let f_axis = 0
let f_axis_bold = 1
let f_tag = 2
let f_name = 3
let f_value = 4

type style = {
  s_bg : Jsx.t;
  s_grid : Jsx.t;
  s_grid_strong : Jsx.t;
  s_border : Jsx.t;
  s_text : Jsx.t;
  s_text_strong : Jsx.t;
  s_crosshair : Jsx.t;
  s_label_bg : Jsx.t;
  s_label_text : Jsx.t;
  s_line : Jsx.t;
  s_line_dim : Jsx.t;
  s_white : Jsx.t;
  s_up : Jsx.t;
  s_down : Jsx.t;
  fonts : Jsx.t array;  (* indexed by font slot *)
  dash_cross : Jsx.t;
  dash_last : Jsx.t;
  dash_none : Jsx.t;
  left : Jsx.t;
  right : Jsx.t;
  center : Jsx.t;
  middle : Jsx.t;
  series : C2d.series_style;
  kinds : Jsx.t array;  (* candle colours by Candles kind *)
  kind_rgba : Theme.rgba array;
  palette : Jsx.t array;  (* indicator line colours *)
  s_draw_fill : Jsx.t;  (* rectangles *)
  (* baseline style: strong away from the base, faint near it *)
  s_up_strong : Jsx.t;
  s_up_faint : Jsx.t;
  s_down_strong : Jsx.t;
  s_down_faint : Jsx.t;
  bands : Jsx.t array;  (* the same, faint, for level bands *)
  s_level : Jsx.t;
  dash_level : Jsx.t;
  fp_up : Jsx.t array;  (* footprint cells by delta, faint to strong *)
  fp_down : Jsx.t array;
}

(* A horizontal band of the plot with its own y scale. The price pane uses
   the model's view and rect; the volume pane the model's volume rect. *)
type pane = {
  rect : View.rect;  (* device px *)
  yv : View.t;  (* x copied from the model's view each frame *)
  mutable weight : float;  (* share of the plot height *)
  mutable ticks : Ticks.numeric;
  mutable labels : string array;
}

(* An indicator on the chart. *)
type study = {
  ind : Indicator.t;
  color : int;  (* first palette index *)
  lods : Lod.out array;  (* per output *)
  hist : Histogram.out;
  pane : pane option;  (* None: drawn over the price *)
}

(* A track of the user's own timestamped points (Track). *)
type track_view = {
  tr : Track.t;
  tcolor : int;  (* palette index *)
  tpane : pane option;  (* None: drawn over the price *)
}

type stats = {
  work : Stats.t;
  geom : Stats.t;
  series : Stats.t;
  axes : Stats.t;
  overlay : Stats.t;
  interval : Stats.t;
}

type t = {
  root : Jsx.t;
  bg : Jsx.t;
  bg_ctx : C2d.t;
  mutable series_canvas : Jsx.t;
  mutable backend : backend;
  mutable kind : renderer_kind;
  ui : Jsx.t;
  ui_ctx : C2d.t;
  mutable model : Model.t;  (* what's drawn: [source], or its bricks *)
  source : Model.t;  (* the data, which the API and the feed change *)
  brick_model : Model.t;
  mutable bricks : Bricks.t option;
  mutable brick_src : Bars.t;  (* the source bars the shown bricks come from *)
  mutable theme : Theme.t;
  mutable style : style;
  mutable name : string;
  mutable on_hover : int -> unit;  (* index under the crosshair, -1 for none *)
  mutable last_hover : int;
  mutable sync_time : float;  (* another chart's crosshair time, nan for none *)
  mutable hover_time : float;  (* the time under this chart's crosshair, nan for none *)
  mutable on_view : unit -> unit;  (* the visible range changed *)
  mutable seen_x0 : float;
  mutable seen_x1 : float;
  mutable quiet_view : bool;  (* the next range change came from [set_time_range] *)
  bg_measure : C2d.measure;
  ui_measure : C2d.measure;
  mutable css_w : float;
  mutable css_h : float;
  mutable dpr : float;
  mutable axis_w : float;  (* price axis, CSS px *)
  time_h : float;  (* time axis, CSS px *)
  mutable y_ticks : Ticks.numeric;  (* in label units (price, % or index) *)
  mutable y_pos : float array;  (* where each tick sits, in view y units *)
  mutable y_labels : string array;
  mutable y_base : float;  (* percent / indexed base the labels were made for *)
  mutable price_dec : int;  (* decimals for prices in legends and tags *)
  fr : Frame.t;  (* scheduling: dirty layers and drivers *)
  mutable animating : bool;
  (* pointer *)
  mutable mx : float;  (* CSS px *)
  mutable my : float;
  mutable hover : bool;
  mutable drag : drag;
  samples_t : float array;  (* recent pointer positions, for inertia *)
  samples_x : float array;
  mutable sample_i : int;
  mutable vel : float;  (* CSS px / ms *)
  mutable last_ts : float;
  stats : stats;
  mutable prev_frame : float;
  mutable observer : Jsx.t;
  default_bars : int;  (* bars shown by [reset] *)
  mutable price_pane : pane;  (* on [model]'s plot and view *)
  mutable volume_pane : pane;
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
  mutable book : Book.t option;  (* depth for the heatmap style, made on first use *)
  footprint : Footprint.t;
  mutable fp_on : bool;  (* footprint style, zoomed in far enough to draw it *)
  mutable bubbles : Float.Array.t;  (* x y r kind *)
  mutable n_bubbles : int;
  mutable ladder : Float.Array.t;  (* the current book at the right edge, as rects *)
  mutable n_ladder : int;
  mutable heat_level : int;
  heat_canvas : Jsx.t;  (* Canvas 2D: the visible depth as a small image *)
  mutable n_markers : int;
  derived : Style.derived;  (* Heikin-Ashi bars, close series *)
  main_lod : Lod.out;  (* the close line of line styles *)
  (* data feed *)
  mutable session : Feed.session option;
  mutable on_feed : Feed.event -> unit;
}

(* Up, down, volume up, volume down. *)
(* Rectangle colours by kind: candles, volume (Candles), then the volume
   profile's value area, the rest of it, and its POC line (Profile). *)
let kind_colors (th : Theme.t) =
  let a = Theme.with_alpha and none = Theme.rgb ~a:0. 0 in
  [| th.up; th.down; a th.up 0.45; a th.down 0.45; a th.up 0.38; a th.down 0.38; a th.up 0.13;
     a th.down 0.13; a th.text_strong 0.5; a th.up 0.2; a th.down 0.2; th.background; th.grid_strong;
     th.ramp.(0); th.ramp.(1); th.ramp.(2); th.line; none; none; none |]

(* Gradient kinds (see Profile.kind_ramp): 32 levels along the theme's ramp
   in four families of opacity, kind = 100 * family + level. *)
let ramp_alpha = [| 0.85; 0.32; 0.42; 0.15 |]

let ramp_color (th : Theme.t) ~family level =
  let t = float_of_int level /. 31. in
  let mix (x : Theme.rgba) (y : Theme.rgba) u =
    { Theme.r = x.r +. ((y.r -. x.r) *. u); g = x.g +. ((y.g -. x.g) *. u); b = x.b +. ((y.b -. x.b) *. u);
      a = 1. }
  in
  let c = if t < 0.5 then mix th.ramp.(0) th.ramp.(1) (2. *. t) else mix th.ramp.(1) th.ramp.(2) ((2. *. t) -. 1.) in
  Theme.with_alpha c ramp_alpha.(family - 1)

let make_style (th : Theme.t) dpr =
  let c x = Jsx.str (Theme.css x) in
  let font weight size =
    Jsx.str (string_of_int weight ^ " " ^ Text.fixed 1 (size *. dpr) ^ "px " ^ th.font)
  in
  let dash a b = Jsx.arr [| Jsx.num (a *. dpr); Jsx.num (b *. dpr) |] in
  {
    s_bg = c th.background; s_grid = c th.grid; s_grid_strong = c th.grid_strong;
    s_border = c th.border; s_text = c th.text; s_text_strong = c th.text_strong;
    s_crosshair = c th.crosshair; s_label_bg = c th.label_bg; s_label_text = c th.label_text;
    s_line = c th.line; s_line_dim = c (Theme.with_alpha th.line 0.55);
    s_white = Jsx.str "#fff"; s_up = c th.up; s_down = c th.down;
    fonts = [| font 400 11.5; font 600 11.5; font 500 11.5; font 600 13.; font 500 13. |];
    dash_cross = dash 4. 4.; dash_last = dash 1. 2.; dash_none = Jsx.arr [||];
    left = Jsx.str "left"; right = Jsx.str "right"; center = Jsx.str "center"; middle = Jsx.str "middle";
    series =
      { C2d.line = c th.line; fill_top = c th.fill_top; fill_bottom = c th.fill_bottom;
        filled = th.fill_top.a > 0.; width = th.line_width *. dpr };
    kinds =
      Array.init 432 (fun k ->
          if k < 20 then c (kind_colors th).(k)
          else if k >= 100 && k mod 100 < 32 then c (ramp_color th ~family:(k / 100) (k mod 100))
          else Jsx.str "transparent");
    kind_rgba = kind_colors th;
    palette = Array.map c th.palette;
    s_draw_fill = c (Theme.with_alpha th.line 0.12);
    s_up_strong = c (Theme.with_alpha th.up 0.28); s_up_faint = c (Theme.with_alpha th.up 0.03);
    s_down_strong = c (Theme.with_alpha th.down 0.28); s_down_faint = c (Theme.with_alpha th.down 0.03);
    bands = Array.map (fun p -> c (Theme.with_alpha p 0.07)) th.palette;
    s_level = c (Theme.with_alpha th.text 0.55);
    dash_level = dash 3. 3.;
    fp_up = Array.init 8 (fun k -> c (Theme.with_alpha th.up (0.08 +. (0.07 *. float_of_int k))));
    fp_down = Array.init 8 (fun k -> c (Theme.with_alpha th.down (0.08 +. (0.07 *. float_of_int k))));
  }

let px_of_css t v = v *. t.dpr
let is_bars t = match Model.data t.model with Model.Bars _ -> true | Model.Line _ -> false

let new_pane ?(rect = View.rect ()) ?(yv = View.create ()) weight =
  { rect; yv; weight; ticks = { Ticks.step = nan; decimals = 0; values = [||] }; labels = [||] }

(* Top to bottom. *)
let panes t =
  let rest = List.filter_map (fun s -> s.pane) t.studies @ List.filter_map (fun k -> k.tpane) t.tracks in
  if is_bars t then t.price_pane :: t.volume_pane :: rest else t.price_pane :: rest

let output_color t (s : study) k =
  let k = match Indicator.spec s.ind with Bollinger _ when k = 2 -> 1 | _ -> k in
  (s.color + k) mod Array.length t.theme.palette

(* Bars whose slot overlaps the view: [i0, i1). *)
let visible_bars t =
  let v = Model.view t.model and n = Model.length t.model in
  (Int.max 0 (int_of_float (Float.ceil (v.x0 -. 0.5))),
   Int.min n (int_of_float (Float.floor (v.x1 +. 0.5)) + 1))

(* Ticks and labels for a pane, rebuilt only when they change. *)
let retick (p : pane) ~lo ~hi ~height_css =
  let yt = Ticks.numeric ~lo ~hi ~count:(Int.max 2 (int_of_float (height_css /. 30.))) in
  let old = p.ticks in
  if not
       (yt.step = old.step && yt.decimals = old.decimals
       && Array.length yt.values = Array.length old.values
       && (Array.length yt.values = 0 || yt.values.(0) = old.values.(0)))
  then begin
    p.ticks <- yt;
    p.labels <- Array.map (fun v -> Ticks.format_number ~decimals:yt.decimals v) yt.values
  end

let pane_scratch = Series.range ()

(* Autoscale an indicator pane over the visible bars. *)
let scale_pane t (s : study) (p : pane) =
  let v = Model.view t.model in
  p.yv.x0 <- v.x0;
  p.yv.x1 <- v.x1;
  (match Indicator.fixed_range s.ind with
  | Some (lo, hi) ->
      p.yv.y0 <- lo;
      p.yv.y1 <- hi
  | None ->
      let i0, i1 = visible_bars t in
      let lo = ref infinity and hi = ref neg_infinity in
      Array.iteri
        (fun k out ->
          Series.minmax out i0 i1 pane_scratch;
          lo := Float.min !lo pane_scratch.lo;
          hi := Float.max !hi pane_scratch.hi;
          match (Indicator.styles s.ind).(k) with
          | Indicator.Histogram ->
              lo := Float.min !lo 0.;
              hi := Float.max !hi 0.
          | Indicator.Line -> ())
        (Indicator.outputs s.ind);
      let lo, hi = if !lo <= !hi then (!lo, !hi) else (-1., 1.) in
      let span = if hi -. lo > 1e-12 then hi -. lo else Float.max 1e-9 (Float.abs hi *. 0.02) in
      p.yv.y0 <- lo -. (span *. 0.1);
      p.yv.y1 <- hi +. (span *. 0.1));
  retick p ~lo:p.yv.y0 ~hi:p.yv.y1 ~height_css:(p.rect.height /. t.dpr)
let plot_right_css t = t.css_w -. t.axis_w
let plot_bottom_css t = t.css_h -. t.time_h

let set_font c t slot = C2d.font c t.style.fonts.(slot)
let measure m c slot s = C2d.measure m c ~font:slot s

let restyle t =
  t.style <- make_style t.theme t.dpr;
  C2d.clear_measures t.bg_measure;
  C2d.clear_measures t.ui_measure

(* ---- Price scale ---- *)

let is_log t = match Model.scale t.model with Model.Log -> true | _ -> false

(* ---- Tracks ---- *)

(* Tracks are placed on the source's bars: hidden while bricks are shown. *)
let tracks_on t = is_bars t && t.model == t.source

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

let scale_track_pane t (k : track_view) (p : pane) =
  let v = Model.view t.model in
  p.yv.x0 <- v.x0;
  p.yv.x1 <- v.x1;
  track_range k v pane_scratch;
  let lo, hi = if pane_scratch.lo <= pane_scratch.hi then (pane_scratch.lo, pane_scratch.hi) else (-1., 1.) in
  let span = if hi -. lo > 1e-12 then hi -. lo else Float.max 1e-9 (Float.abs hi *. 0.02) in
  p.yv.y0 <- lo -. (span *. 0.1);
  p.yv.y1 <- hi +. (span *. 0.1);
  retick p ~lo:p.yv.y0 ~hi:p.yv.y1 ~height_css:(p.rect.height /. t.dpr)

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
  | Track.Buys | Track.Sells ->
      let pts = Lod.points lod and n = Lod.length lod in
      let need = 4 * (t.n_bubbles + n) in
      if need > Float.Array.length t.bubbles then begin
        let bs = Float.Array.create (need + (need / 2)) in
        Float.Array.blit t.bubbles 0 bs 0 (4 * t.n_bubbles);
        t.bubbles <- bs
      end;
      let kind = match Track.style k.tr with Track.Buys -> 0. | _ -> 1. in
      for j = 0 to n - 1 do
        let x = Float.Array.get pts (2 * j) in
        if x < Lod.break then begin
          let p = 4 * t.n_bubbles in
          Float.Array.set t.bubbles p x;
          Float.Array.set t.bubbles (p + 1) (Float.Array.get pts ((2 * j) + 1));
          Float.Array.set t.bubbles (p + 2) (3.5 *. t.dpr);
          Float.Array.set t.bubbles (p + 3) kind;
          t.n_bubbles <- t.n_bubbles + 1
        end
      done;
      t.track_dots <- true


let session_mode t =
  match t.chart_style with
  | Style.Svp -> Some Sessions.Volume
  | Style.Tpo -> Some Sessions.Tpo
  | Style.Candles | Style.Hollow | Style.Volume_candles | Style.Heikin_ashi | Style.Bars
  | Style.High_low | Style.Columns | Style.Line | Style.Markers | Style.Step | Style.Area
  | Style.Hlc_area | Style.Baseline | Style.Footprint | Style.Heatmap | Style.Renko | Style.Line_break
  | Style.Kagi | Style.Point_figure -> None

let[@inline] put_marker a k x0 y0 x1 y1 kind =
  let p = k * Candles.stride in
  Float.Array.unsafe_set a p x0;
  Float.Array.unsafe_set a (p + 1) y0;
  Float.Array.unsafe_set a (p + 2) x1;
  Float.Array.unsafe_set a (p + 3) y1;
  Float.Array.unsafe_set a (p + 4) kind

(* Dots on the close line, one per bar when bars are wide enough, in the
   line's colour (kind 16): two overlapping rects in a plus, which reads as
   round at this size. *)
let markers t ~group =
  t.n_markers <- 0;
  let m = t.model in
  let v = Model.view m and pr = Model.plot m in
  let px_per_bar = pr.width /. (v.x1 -. v.x0) in
  match t.chart_style with
  | Style.Markers when group = 1 && px_per_bar >= 3.5 *. t.dpr ->
      let lod = t.main_lod in
      let n = Lod.length lod and pts = Lod.points lod in
      let need = 2 * n * Candles.stride in
      if need > Float.Array.length t.markers then t.markers <- Float.Array.create (need + (need / 2));
      let a = t.markers in
      (* Odd sizes centre on the line; about twice its width. *)
      let h = Float.floor (Float.max 1. (Float.min (2. *. t.dpr) (px_per_bar *. 0.3))) in
      for i = 0 to n - 1 do
        let x = Float.Array.get pts (2 * i) and y = Float.Array.get pts ((2 * i) + 1) in
        if x < Lod.break then begin
          let x = Float.round x and y = Float.round y in
          let k = t.n_markers and r = Float.max 1. (Float.floor (h /. 2.)) in
          put_marker a k (x -. h) (y -. h +. r) (x +. h +. 1.) (y +. h +. 1. -. r) 16.;
          put_marker a (k + 1) (x -. h +. r) (y -. h) (x +. h +. 1. -. r) (y +. h +. 1.) 16.;
          t.n_markers <- t.n_markers + 2
        end
      done
  | _ -> ()

let book t =
  match t.book with
  | Some b -> b
  | None ->
      let b = Book.create () in
      t.book <- Some b;
      b

let heat_on t = is_bars t && match t.chart_style with Style.Heatmap -> true | _ -> false

(* Heatmap extras: trade bubbles (zoomed in far enough to tell bars apart)
   and the current book as bars against the right edge. *)
let heat_geometry t bars ~group =
  t.n_bubbles <- 0;
  t.n_ladder <- 0;
  let bk = book t in
  Book.sync bk bars;
  let k = ref 0 in
  while 1 lsl !k < group do incr k done;
  t.heat_level <- !k;
  let m = t.model in
  let v = Model.view m and pr = Model.plot m in
  let sx = pr.width /. (v.x1 -. v.x0) and sy = pr.height /. (v.y1 -. v.y0) in
  let lg = is_log t in
  let py p = pr.top +. ((v.y1 -. (if lg then View.log_y p else p)) *. sy) in
  let n = Bars.length bars in
  let i0 = Int.max (Book.first bk) (int_of_float (Float.floor v.x0)) in
  let i1 = Int.min (n - 1) (int_of_float (Float.ceil v.x1)) in
  if group <= 2 && i0 <= i1 then begin
    let biggest = ref 0. in
    for i = i0 to i1 do
      for q = 0 to Book.trades_per - 1 do
        biggest := Float.max !biggest (Book.trade_size bk i q)
      done
    done;
    let rmax = Float.min (14. *. t.dpr) (Float.max (3. *. t.dpr) (sx *. 1.4)) in
    let need = 4 * (i1 - i0 + 1) * Book.trades_per in
    if need > Float.Array.length t.bubbles then t.bubbles <- Float.Array.create (need + (need / 2));
    if !biggest > 0. then
      for i = i0 to i1 do
        for q = 0 to Book.trades_per - 1 do
          let size = Book.trade_size bk i q in
          let r = rmax *. sqrt (size /. !biggest) in
          if r >= 2. *. t.dpr then begin
            let p = 4 * t.n_bubbles in
            Float.Array.set t.bubbles p (pr.left +. ((float_of_int i -. v.x0) *. sx));
            Float.Array.set t.bubbles (p + 1) (py (Book.trade_price bk i q));
            Float.Array.set t.bubbles (p + 2) r;
            Float.Array.set t.bubbles (p + 3) (if Book.trade_buy bk i q then 0. else 1.);
            t.n_bubbles <- t.n_bubbles + 1
          end
        done
      done
  end;
  (* The book now: bids below the price, asks above, against the axis. *)
  if n > Book.first bk then begin
    let last = n - 1 and rows = Book.rows bk and tick = Book.tick bk and r0 = Book.row0 bk in
    let close = Bars.close bars last in
    let need = rows * Candles.stride in
    if need > Float.Array.length t.ladder then t.ladder <- Float.Array.create (need + (need / 2));
    let right = pr.left +. pr.width and width = Float.round (pr.width *. 0.09) in
    for r = 0 to rows - 1 do
      let d = Book.depth bk last r in
      if d > 0.02 then begin
        let lo = float_of_int (r0 + r) *. tick in
        let y0 = Float.round (py (lo +. tick)) and y1 = Float.round (py lo) in
        let y1 = if y1 -. y0 >= 3. then y1 -. 1. else Float.max y1 (y0 +. 1.) in
        if y1 > pr.top && y0 < pr.top +. pr.height then begin
          let w = Float.max 1. (Float.round (width *. d)) in
          let p = t.n_ladder * Candles.stride in
          Float.Array.set t.ladder p (right -. w);
          Float.Array.set t.ladder (p + 1) y0;
          Float.Array.set t.ladder (p + 2) right;
          Float.Array.set t.ladder (p + 3) y1;
          Float.Array.set t.ladder (p + 4) (if lo +. tick <= close then 2. else 3.);
          t.n_ladder <- t.n_ladder + 1
        end
      end
    done
  end

(* Canvas 2D heatmap: the visible groups and rows as a small image, one
   pixel each, scaled over the plot without smoothing. *)
let heat_lut = ref ([||], ([||] : Theme.rgba array))

let lut (th : Theme.t) =
  if Array.length (fst !heat_lut) > 0 && snd !heat_lut == th.heat then fst !heat_lut
  else begin
    let at = [| 0.; 0.1; 0.32; 0.58; 0.82; 1. |] in
    let l =
      Array.init 256 (fun b ->
          let v = float_of_int b /. 255. in
          let s = ref 1 in
          while !s < 5 && v > at.(!s) do incr s done;
          let a = th.heat.(!s - 1) and c = th.heat.(!s) in
          let u = if b = 0 then 0. else (v -. at.(!s - 1)) /. (at.(!s) -. at.(!s - 1)) in
          let mix x y = x +. ((y -. x) *. u) in
          let ch x = Float.round (Float.min 1. (Float.max 0. x) *. 255.) in
          let alpha = if b = 0 then 0. else mix a.a c.a in
          (* Little-endian RGBA in one Uint32. *)
          ch (mix a.r c.r) +. (ch (mix a.g c.g) *. 256.) +. (ch (mix a.b c.b) *. 65536.)
          +. (ch alpha *. 16777216.))
    in
    heat_lut := (l, th.heat);
    l
  end

external fset : Jsx.t -> int -> float -> unit = "caml_js_set"

let draw_heat_c2d t ctx =
  match t.book with
  | Some bk when heat_on t && Book.length bk > Book.first bk && Book.rows bk > 0 ->
      let m = t.model in
      let v = Model.view m and pr = Model.plot m in
      let k = t.heat_level and org = Book.origin bk in
      let n = Book.length bk in
      let i0 = Int.max (Book.first bk) (int_of_float (Float.floor v.x0)) in
      let i1 = Int.min (n - 1) (int_of_float (Float.ceil v.x1)) in
      Book.prepare bk k;
      let a, b = Book.entries bk k in
      let j0 = Int.max a ((i0 + org) asr k) and j1 = Int.min (b - 1) ((i1 + org) asr k) in
      let lg = is_log t in
      let lo = if lg then exp v.y0 else v.y0 and hi = if lg then exp v.y1 else v.y1 in
      let rows = Book.rows bk and tick = Book.tick bk and r0 = Book.row0 bk in
      let ra = Int.max 0 (int_of_float (Float.floor (lo /. tick)) - r0)
      and rb = Int.min (rows - 1) (int_of_float (Float.floor (hi /. tick)) - r0) in
      if j0 <= j1 && ra <= rb then begin
        let w = j1 - j0 + 1 and h = rb - ra + 1 in
        let cv = t.heat_canvas in
        if Jsx.to_int (Jsx.get cv "width") <> w then Jsx.set cv "width" (Jsx.int w);
        if Jsx.to_int (Jsx.get cv "height") <> h then Jsx.set cv "height" (Jsx.int h);
        let c2 = Jsx.call cv "getContext" [| Jsx.str "2d" |] in
        let img = Jsx.call c2 "createImageData" [| Jsx.int w; Jsx.int h |] in
        let px = Jsx.new_ (Jsx.get Jsx.global "Uint32Array") [| Jsx.get (Jsx.get img "data") "buffer" |] in
        let l = lut t.theme in
        for x = 0 to w - 1 do
          let bytes, off = Book.column bk ~k ~j:(j0 + x) in
          for y = 0 to h - 1 do
            let byte = Char.code (Bytes.unsafe_get bytes (off + rb - y)) in
            if byte > 0 then fset px ((y * w) + x) l.(byte)
          done
        done;
        ignore (Jsx.call c2 "putImageData" [| img; Jsx.int 0; Jsx.int 0 |]);
        let sx = pr.width /. (v.x1 -. v.x0) and sy = pr.height /. (v.y1 -. v.y0) in
        let g = float_of_int (1 lsl k) in
        let bar_x i = pr.left +. ((i -. 0.5 -. v.x0) *. sx) in
        let dx = bar_x ((float_of_int j0 *. g) -. float_of_int org) in
        let dw = float_of_int w *. g *. sx in
        let py p = pr.top +. ((v.y1 -. (if lg then View.log_y p else p)) *. sy) in
        let top = py (float_of_int (r0 + rb + 1) *. tick) and bottom = py (float_of_int (r0 + ra) *. tick) in
        C2d.clipped ctx pr (fun () ->
            Jsx.set ctx "imageSmoothingEnabled" (Jsx.bool false);
            ignore
              (Jsx.call ctx "drawImage"
                 [| cv; Jsx.num dx; Jsx.num top; Jsx.num dw; Jsx.num (bottom -. top) |]))
      end
  | _ -> ()

let session_rects t = match session_mode t with Some _ -> Sessions.length t.sessions | None -> 0

let line_style t =
  is_bars t
  &&
  match t.chart_style with
  | Style.Line | Style.Markers | Style.Step | Style.Area | Style.Hlc_area | Style.Baseline
  | Style.Heatmap -> true
  | _ -> false

(* The %, log and auto toggles in the corner under the price axis. *)
let corner_labels = [| "%"; "log"; "A" |]

let corner_on t k =
  match (k, Model.scale t.model) with
  | 0, Model.Percent | 1, Model.Log -> true
  | 2, _ -> Model.autoscale t.model
  | _ -> false

let percent_text p = (if p >= 0. then "+" else "") ^ Text.fixed 2 p ^ "%"

(* A price as the price axis shows it in the current mode. *)
let price_text t price =
  let m = t.model in
  let base = Model.scale_base m in
  match Model.scale m with
  | Model.Percent when base > 0. -> percent_text ((price /. base -. 1.) *. 100.)
  | Model.Indexed when base > 0. -> Text.fixed 2 (100. *. price /. base)
  | _ -> Ticks.format_number ~decimals:t.price_dec price

(* Ticks for the price axis in the current mode: label values, where they
   sit in view y units, and their labels (rebuilt only when they change). *)
let price_ticks t =
  let m = t.model in
  let v = Model.view m and plot = Model.plot m in
  let count = Int.max 2 (int_of_float (plot.height /. t.dpr /. 46.)) in
  let base = Model.scale_base m in
  let lo = Model.of_y m v.y0 and hi = Model.of_y m v.y1 in
  (* Prices in tags and legends: a decimal more than a linear axis would use. *)
  t.price_dec <- Int.max 2 ((Ticks.numeric ~lo ~hi ~count).decimals + 1);
  let relabel ~base yt to_pos label =
    let old = t.y_ticks in
    let same =
      yt.Ticks.decimals = old.decimals
      && Array.length yt.values = Array.length old.values
      && Array.for_all2 Float.equal yt.values old.values
      && Float.equal base t.y_base
    in
    t.y_pos <- Array.map to_pos yt.values;
    if not same then begin
      t.y_ticks <- yt;
      t.y_base <- base;
      t.y_labels <- Array.map (label yt.decimals) yt.values
    end
  in
  let plain d v = Ticks.format_number ~decimals:d v in
  match Model.scale m with
  | Model.Log ->
      relabel ~base:nan (Ticks.log ~lo ~hi ~count) (fun p -> Model.to_y m p) plain
  | Model.Percent when base > 0. ->
      let pct p = (p /. base -. 1.) *. 100. in
      relabel ~base (Ticks.numeric ~lo:(pct lo) ~hi:(pct hi) ~count)
        (fun q -> base *. (1. +. (q /. 100.)))
        (fun d q -> (if q > 0. then "+" else "") ^ Text.fixed d q ^ "%")
  | Model.Indexed when base > 0. ->
      relabel ~base (Ticks.numeric ~lo:(100. *. lo /. base) ~hi:(100. *. hi /. base) ~count)
        (fun q -> base *. q /. 100.)
        plain
  | _ -> relabel ~base:nan (Ticks.numeric ~lo ~hi ~count) Fun.id plain

(* Dirty bits: [dirty_geom] redraws every layer (geometry, series, axes),
   [dirty_ui] only the overlay. *)
let dirty_geom = 1
let dirty_ui = 2
let request t = Frame.request t.fr
let invalidate t = Frame.invalidate t.fr dirty_geom

let rec frame t ts =
  let start = Jsx.now () in
  let keep = ref (Frame.run_drivers t.fr ts) in
  if t.vel <> 0. then begin
    let dt = Float.min 50. (ts -. t.last_ts) in
    Model.pan_px t.model (t.vel *. dt *. t.dpr);
    t.vel <- t.vel *. exp (-.dt /. 325.);
    if Float.abs t.vel < 0.01 then t.vel <- 0.;
    Frame.mark t.fr dirty_geom;
    keep := true
  end;
  t.last_ts <- ts;
  let geom = Frame.is_dirty t.fr dirty_geom and ui = Frame.is_dirty t.fr dirty_ui in
  let st = t.stats in
  if geom then begin
    let g0 = Jsx.now () in
    update_geometry t;
    let g1 = Jsx.now () in
    draw_series t;
    let g2 = Jsx.now () in
    draw_bg t;
    Stats.add st.geom (g1 -. g0);
    Stats.add st.series (g2 -. g1);
    Stats.add st.axes (Jsx.now () -. g2)
  end;
  if geom || ui then begin
    let u0 = Jsx.now () in
    draw_ui t;
    Stats.add st.overlay (Jsx.now () -. u0)
  end;
  Frame.clear t.fr;
  if geom then begin
    let v = Model.view t.model in
    if v.x0 <> t.seen_x0 || v.x1 <> t.seen_x1 then begin
      t.seen_x0 <- v.x0;
      t.seen_x1 <- v.x1;
      if t.quiet_view then t.quiet_view <- false else t.on_view ()
    end
  end;
  if geom || ui || !keep then begin
    Stats.add st.work (Jsx.now () -. start);
    (* Count every gap during continuous animation; otherwise skip idle gaps. *)
    if t.prev_frame > 0. && (t.animating || ts -. t.prev_frame < 100.) then
      Stats.add st.interval (ts -. t.prev_frame);
    t.prev_frame <- ts
  end;
  t.animating <- !keep;
  !keep

(* Point [model] at what the style draws: the source, or bricks made from
   it, kept in step with it. The panes follow [model]'s plot and view. *)
and sync_display t =
  let show m =
    if t.model != m then begin
      Model.set_scale m (Model.scale t.model);
      Model.set_autoscale m (Model.autoscale t.model);
      t.model <- m;
      t.price_pane <- new_pane ~rect:(Model.plot m) ~yv:(Model.view m) t.price_pane.weight;
      t.volume_pane <- new_pane ~rect:(Model.volume_plot m) t.volume_pane.weight;
      true
    end
    else false
  in
  match (Style.bricks t.chart_style, Model.data t.source) with
  | Some kind, Model.Bars src ->
      let fresh = match t.bricks with Some bk -> Bricks.kind bk <> kind | None -> true in
      if fresh then t.bricks <- Some (Bricks.create kind);
      let bk = Option.get t.bricks and bm = t.brick_model in
      let before = Bricks.bars bk and v = Model.view bm in
      let was = Model.length bm in
      let follow = t.model == bm && float_of_int (was - 1) >= v.x0 && float_of_int (was - 1) <= v.x1 in
      Bricks.sync bk src;
      let now = Bricks.bars bk and n = Bars.length (Bricks.bars bk) in
      let switched = show bm in
      if switched || fresh || now != before || src != t.brick_src then begin
        if switched || fresh || src != t.brick_src || not (Model.has_data bm) then begin
          Model.set_data bm (Model.Bars now);
          Model.show_last bm t.default_bars
        end
        else begin
          (* Rebuilt for history in front: the same distance from the end. *)
          let x0 = v.x0 -. float_of_int was and x1 = v.x1 -. float_of_int was in
          Model.set_data bm (Model.Bars now);
          v.x0 <- x0 +. float_of_int n;
          v.x1 <- x1 +. float_of_int n
        end;
        t.brick_src <- src
      end
      else if follow && n > was then View.pan_x v (float_of_int (n - was));
      (* Near the first brick: have the feed fetch older history. *)
      if v.x0 < View.span_x v then begin
        let sv = Model.view t.source in
        sv.x0 <- 0.;
        sv.x1 <- 1.
      end
  | _ ->
      if show t.source && Model.has_data t.source then Model.show_last t.source t.default_bars

and update_geometry t =
  sync_display t;
  (* Older history when the view nears the left edge (one request at a time). *)
  Option.iter Feed.backfill t.session;
  let m = t.model in
  let v = Model.view m and plot = Model.plot m and vol = Model.volume_plot m in
  (* Stack the panes by weight, 1 px apart. *)
  let ps = panes t in
  let total = Float.round (px_of_css t (plot_bottom_css t)) in
  let count = List.length ps in
  let avail = total -. float_of_int (count - 1) in
  let wsum = List.fold_left (fun a (p : pane) -> a +. p.weight) 0. ps in
  let top = ref 0. in
  List.iteri
    (fun i (p : pane) ->
      let h = if i = count - 1 then total -. !top else Float.round (avail *. p.weight /. wsum) in
      p.rect.left <- 0.;
      p.rect.top <- !top;
      p.rect.height <- Float.max 0. h;
      top := !top +. h +. 1.)
    ps;
  if not (is_bars t) then vol.height <- 0.;
  (* Indicators first: overlays widen the price scale, and pane labels
     count towards the axis width. *)
  (match Model.data m with
  | Model.Bars b ->
      List.iter
        (fun st ->
          Indicator.update st.ind b;
          match st.pane with Some p -> scale_pane t st p | None -> ())
        t.studies;
      if tracks_on t then begin
        let interval = bar_seconds t b in
        List.iter
          (fun k ->
            Track.sync k.tr b ~interval;
            Option.iter (scale_track_pane t k) k.tpane)
          t.tracks
      end
  | Model.Line _ -> ());
  if Model.autoscale m then begin
    let i0, i1 = Model.visible m in
    let lo = ref infinity and hi = ref neg_infinity in
    let widen (r : Series.range) =
      lo := Float.min !lo r.lo;
      hi := Float.max !hi r.hi
    in
    (* Line styles scale to the closes, Heikin-Ashi to its own bars. *)
    let data =
      match (Model.data m, t.chart_style) with
      | Model.Bars b, (Style.Line | Style.Markers | Style.Step | Style.Area | Style.Baseline) ->
          Series.minmax (Style.closes t.derived b) i0 i1 pane_scratch;
          widen pane_scratch;
          false
      | Model.Bars b, Style.Heikin_ashi ->
          Bars.price_range (Style.heikin_ashi t.derived b) i0 i1 pane_scratch;
          widen pane_scratch;
          true
      | _ -> true
    in
    List.iter
      (fun st ->
        if Option.is_none st.pane then
          Array.iter
            (fun out ->
              Series.minmax out i0 i1 pane_scratch;
              lo := Float.min !lo pane_scratch.lo;
              hi := Float.max !hi pane_scratch.hi)
            (Indicator.outputs st.ind))
      t.studies;
    if tracks_on t then
      List.iter
        (fun k ->
          if Option.is_none k.tpane then begin
            track_range k v pane_scratch;
            widen pane_scratch
          end)
        t.tracks;
    Model.autoscale_y ~data ~lo:!lo ~hi:!hi m
  end;
  (* Price labels decide the axis width, which decides the plot width. *)
  price_ticks t;
  let c = t.bg_ctx in
  set_font c t f_axis;
  let widest = ref 0. in
  let measure_all labels =
    Array.iter (fun s -> widest := Float.max !widest (measure t.bg_measure c f_axis s)) labels
  in
  measure_all t.y_labels;
  List.iter (fun st -> Option.iter (fun (p : pane) -> measure_all p.labels) st.pane) t.studies;
  List.iter (fun k -> Option.iter (fun (p : pane) -> measure_all p.labels) k.tpane) t.tracks;
  if Model.has_data m then
    widest :=
      Float.max !widest
        (measure t.bg_measure c f_axis
           (price_text t (Model.last_value m)));
  let want = Float.max 56. (Float.ceil ((!widest /. t.dpr) +. 22.)) in
  if want > t.axis_w || want < t.axis_w -. 10. then t.axis_w <- want;
  let width = Float.round (px_of_css t (plot_right_css t)) in
  List.iter (fun (p : pane) -> p.rect.width <- width) ps;
  match Model.data m with
  | Model.Line s -> Lod.compute s v plot (Model.lod m)
  | Model.Bars b ->
      let candles = Model.candles m in
      t.fp_on <- false;
      (match t.chart_style with
      | Style.Footprint ->
          Footprint.sync t.footprint b;
          t.fp_on <- plot.width /. (v.x1 -. v.x0) >= 52. *. t.dpr
      | _ -> ());
      Candles.set_layout candles (if t.fp_on then Candles.Hidden else Style.layout t.chart_style);
      let shown = match t.chart_style with Style.Heikin_ashi -> Style.heikin_ashi t.derived b | _ -> b in
      Candles.compute shown v ~price:plot ~volume:vol ~min_px:(Float.max 3. (2.5 *. t.dpr))
        ~wick:(Float.max 1. (Float.floor t.dpr)) candles;
      let group = Candles.group candles and origin = Candles.origin candles in
      (match session_mode t with
      | Some mode ->
          let tpo = match mode with Sessions.Tpo -> true | Sessions.Volume -> false in
          Sessions.compute b v plot ~mode ~log:(is_log t)
            ~row_px:(Float.round ((if tpo then 7. else 5.) *. t.dpr))
            ~min_px:((if tpo then 48. else 36.) *. t.dpr) ~line:(Float.max 1. (Float.floor t.dpr)) t.sessions;
          (* Zoomed out too far for TPO blocks: show the candles instead. *)
          if tpo && not (Sessions.active t.sessions) then begin
            Candles.set_layout candles Candles.Body;
            Candles.compute shown v ~price:plot ~volume:vol ~min_px:(Float.max 3. (2.5 *. t.dpr))
              ~wick:(Float.max 1. (Float.floor t.dpr)) candles
          end
      | None -> ());
      if t.vp then
        Profile.compute b v plot ~log:(is_log t) ~row_px:(Float.round (5. *. t.dpr))
          ~width:(Float.round (plot.width *. 0.22)) ~line:(Float.max 1. (Float.floor t.dpr)) t.profile;
      if line_style t then begin
        Lod.set_log t.main_lod (is_log t);
        Lod.compute_grouped (Style.closes t.derived b) v plot ~group ~origin t.main_lod;
        (match t.chart_style with
        | Style.Step when group = 1 -> Lod.stepped t.main_lod
        | _ -> ());
        markers t ~group
      end
      else t.n_markers <- 0;
      if heat_on t then heat_geometry t b ~group else (t.n_bubbles <- 0; t.n_ladder <- 0);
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
        t.studies;
      t.track_dots <- false;
      t.all_plot.width <- plot.width;
      t.all_plot.height <- plot_bottom_px t;
      if tracks_on t then List.iter (track_geometry t) t.tracks

(* The close line of line styles, as [part]s through [area ~part ~base ~clip]:
   a plain line, a line filled to the pane's bottom, or the two sides of a
   baseline in the middle of the pane, each filled towards it. Backends pick
   their own (cached) colours per part. *)
and main_line t ~area =
  let pr = Model.plot t.model in
  match t.chart_style with
  | Style.Line | Style.Markers | Style.Step | Style.Hlc_area ->
      area ~part:`Line ~base:(pr.top +. pr.height) ~clip:pr
  | Style.Heatmap -> area ~part:`Price ~base:(pr.top +. pr.height) ~clip:pr
  | Style.Area -> area ~part:`Area ~base:(pr.top +. pr.height) ~clip:pr
  | Style.Baseline ->
      let base = Float.round (pr.top +. (pr.height /. 2.)) in
      area ~part:`Up ~base ~clip:{ pr with View.height = base -. pr.top };
      area ~part:`Down ~base ~clip:{ pr with View.top = base; height = pr.top +. pr.height -. base }
  | Style.Candles | Style.Hollow | Style.Volume_candles | Style.Heikin_ashi | Style.Bars
  | Style.High_low | Style.Columns | Style.Svp | Style.Tpo | Style.Footprint | Style.Renko
  | Style.Line_break | Style.Kagi | Style.Point_figure -> ()

(* Lines of every study, in order: [(color, clip, lod)]. *)
and study_lines t f =
  List.iter
    (fun st ->
      let clip = match st.pane with Some p -> p.rect | None -> Model.plot t.model in
      Array.iteri
        (fun k style ->
          match style with
          | Indicator.Line -> f (output_color t st k) clip st.lods.(k)
          | Indicator.Histogram -> ())
        (Indicator.styles st.ind))
    t.studies;
  if tracks_on t then
    List.iter
      (fun k ->
        match Track.style k.tr with
        | Track.Line | Track.Step ->
            f k.tcolor (match k.tpane with Some p -> p.rect | None -> Model.plot t.model) (Track.lod k.tr)
        | Track.Buys | Track.Sells -> ())
      t.tracks

and draw_series t =
  let m = t.model in
  let w = Jsx.fl t.series_canvas "width" and h = Jsx.fl t.series_canvas "height" in
  let plot = Model.plot m and vol = Model.volume_plot m in
  let line_w = Float.max 1. (1.25 *. t.dpr) in
  let histos =
    List.filter_map
      (fun st ->
        match st.pane with
        | Some p when Histogram.length st.hist > 0 -> Some (st.hist, p.rect)
        | _ -> None)
      t.studies
  in
  match (Model.data m, t.backend) with
  | _, Pending -> ()
  | Model.Line _, Gpu g ->
      let f = Gpu.begin_frame g and lod = Model.lod m in
      Gpu.line g f ~color:t.theme.line ~width:(t.theme.line_width *. t.dpr)
        ~fill:(t.theme.fill_top, t.theme.fill_bottom) ~clip:plot (Lod.points lod) (Lod.length lod);
      Gpu.end_frame g f
  | Model.Line _, C2d c ->
      let lod = Model.lod m in
      C2d.clear c w h;
      C2d.draw_series c t.style.series ~plot (Lod.points lod) (Lod.length lod)
  | Model.Bars _, Gpu g ->
      let f = Gpu.begin_frame g and o = Model.candles m in
      let nc = Candles.candle_rects o and nv = Candles.volume_rects o in
      (match t.book with
      | Some bk when heat_on t ->
          Gpu.heatmap g f bk (Model.view m) plot ~k:t.heat_level ~log:(is_log t) ~stops:t.theme.heat
      | _ -> ());
      Gpu.rects g f ~colors:t.style.kind_rgba
        ({ Gpu.rs = t.ladder; first = 0; count = t.n_ladder; clip = plot }
        :: { Gpu.rs = Profile.rects t.profile; first = 0; count = (if t.vp then Profile.length t.profile else 0);
           clip = plot }
        :: { Gpu.rs = Sessions.rects t.sessions; first = 0; count = session_rects t; clip = plot }
        :: { Gpu.rs = Candles.rects o; first = 0; count = nc; clip = plot }
        :: { Gpu.rs = Candles.rects o; first = nc; count = nv; clip = vol }
        :: List.map
             (fun (hs, clip) ->
               { Gpu.rs = Histogram.rects hs; first = 0; count = Histogram.length hs; clip })
             histos);
      let th = t.theme in
      main_line t ~area:(fun ~part ~base ~clip ->
          let color, fill =
            match part with
            | `Line -> (th.line, None)
            | `Price -> (th.text_strong, None)
            | `Area -> (th.line, Some (th.fill_top, th.fill_bottom))
            | `Up -> (th.up, Some (Theme.with_alpha th.up 0.28, Theme.with_alpha th.up 0.03))
            | `Down -> (th.down, Some (Theme.with_alpha th.down 0.03, Theme.with_alpha th.down 0.28))
          in
          Gpu.line g f ~color ~width:(th.line_width *. t.dpr) ?fill ~base ~clip
            (Lod.points t.main_lod) (Lod.length t.main_lod));
      study_lines t (fun color clip lod ->
          Gpu.line g f ~color:t.theme.palette.(color) ~width:line_w ~clip (Lod.points lod)
            (Lod.length lod));
      if t.n_markers > 0 then
        Gpu.rects ~top:true g f ~colors:t.style.kind_rgba
          [ { Gpu.rs = t.markers; first = 0; count = t.n_markers; clip = plot } ];
      Gpu.bubbles g f ~colors:t.style.kind_rgba t.bubbles ~count:t.n_bubbles
        ~clip:(if t.track_dots then t.all_plot else plot);
      Gpu.end_frame g f
  | Model.Bars _, C2d c ->
      let o = Model.candles m in
      let nc = Candles.candle_rects o and nv = Candles.volume_rects o in
      C2d.clear c w h;
      draw_heat_c2d t c;
      C2d.draw_rects c ~colors:t.style.kinds ~clip:plot t.ladder ~first:0 ~count:t.n_ladder;
      if t.vp then
        C2d.draw_rects c ~colors:t.style.kinds ~clip:plot (Profile.rects t.profile) ~first:0
          ~count:(Profile.length t.profile);
      C2d.draw_rects c ~colors:t.style.kinds ~clip:plot (Sessions.rects t.sessions) ~first:0
        ~count:(session_rects t);
      C2d.draw_rects c ~colors:t.style.kinds ~clip:plot (Candles.rects o) ~first:0 ~count:nc;
      C2d.draw_rects c ~colors:t.style.kinds ~clip:vol (Candles.rects o) ~first:nc ~count:nv;
      List.iter
        (fun (hs, clip) ->
          C2d.draw_rects c ~colors:t.style.kinds ~clip (Histogram.rects hs) ~first:0
            ~count:(Histogram.length hs))
        histos;
      let s = t.style in
      main_line t ~area:(fun ~part ~base ~clip ->
          let pts = Lod.points t.main_lod and n = Lod.length t.main_lod in
          let width = t.theme.line_width *. t.dpr in
          let area line fill_top fill_bottom =
            C2d.draw_area c ~line ~width ~fill_top ~fill_bottom ~base ~clip pts n
          in
          match part with
          | `Line -> C2d.draw_line c ~color:s.s_line ~width ~clip pts n
          | `Price -> C2d.draw_line c ~color:s.s_text_strong ~width ~clip pts n
          | `Area -> area s.s_line s.series.fill_top s.series.fill_bottom
          | `Up -> area s.s_up s.s_up_strong s.s_up_faint
          | `Down -> area s.s_down s.s_down_faint s.s_down_strong);
      study_lines t (fun color clip lod ->
          C2d.draw_line c ~color:t.style.palette.(color) ~width:line_w ~clip (Lod.points lod)
            (Lod.length lod));
      C2d.draw_rects c ~colors:t.style.kinds ~clip:plot t.markers ~first:0 ~count:t.n_markers;
      C2d.draw_bubbles c ~colors:t.style.kinds t.bubbles ~count:t.n_bubbles
        ~clip:(if t.track_dots then t.all_plot else plot)

(* Bottom of the plotting area: the last pane's bottom. *)
and plot_bottom_px t =
  List.fold_left (fun a (p : pane) -> Float.max a (p.rect.top +. p.rect.height)) 0. (panes t)

and draw_bg t =
  let c = t.bg_ctx and s = t.style and m = t.model and d = t.dpr in
  let v = Model.view m and pr = Model.plot m and vol = Model.volume_plot m in
  let w = Jsx.fl t.bg "width" and h = Jsx.fl t.bg "height" in
  let pw = pr.width and pb = plot_bottom_px t in
  C2d.fill_style c s.s_bg;
  C2d.fill_rect c 0. 0. w h;
  (* Horizontal grid + labels for a pane: [yv] maps values into [r]. *)
  let grid (yv : View.t) (r : View.rect) values labels =
    let inside y = y >= r.top && y <= r.top +. r.height in
    C2d.line_width c 1.;
    C2d.stroke_style c s.s_grid;
    C2d.begin_path c;
    Array.iter (fun y -> let y = View.py yv r y in if inside y then C2d.hline c 0. pw y) values;
    C2d.stroke c;
    set_font c t f_axis;
    C2d.fill_style c s.s_text;
    C2d.text_align c s.left;
    C2d.text_baseline c s.middle;
    Array.iteri
      (fun i y ->
        let y = View.py yv r y in
        if y >= r.top +. (6. *. d) && y <= r.top +. r.height -. (6. *. d) then
          C2d.fill_text c labels.(i) (pw +. (10. *. d)) (Float.round y))
      values
  in
  grid v pr t.y_pos t.y_labels;
  (* Volume scale: the visible maximum. *)
  let vtop = Candles.volume_top (Model.candles m) in
  if is_bars t && vtop > 0. && vol.height > 30. *. d then begin
    let y = vol.top +. (vol.height *. (1. -. (1. /. 1.1))) in
    C2d.fill_text c (Text.compact (vtop /. 1.1)) (pw +. (10. *. d)) (Float.round y)
  end;
  (* Indicator panes: grid, labels, reference levels. *)
  List.iter
    (fun st ->
      match st.pane with
      | None -> ()
      | Some p ->
          grid p.yv p.rect p.ticks.values p.labels;
          let levels = Indicator.levels st.ind in
          (* Two levels (RSI's 30/70): shade the band between them. *)
          if Array.length levels = 2 then begin
            let y0 = View.py p.yv p.rect levels.(1) and y1 = View.py p.yv p.rect levels.(0) in
            C2d.fill_style c s.bands.(output_color t st 0);
            C2d.fill_rect c 0. y0 pw (y1 -. y0)
          end;
          if Array.length levels > 0 then begin
            C2d.stroke_style c s.s_level;
            C2d.set_dash c s.dash_level;
            C2d.begin_path c;
            Array.iter (fun lv -> C2d.hline c 0. pw (View.py p.yv p.rect lv)) levels;
            C2d.stroke c;
            C2d.set_dash c s.dash_none
          end)
    t.studies;
  List.iter (fun k -> Option.iter (fun (p : pane) -> grid p.yv p.rect p.ticks.values p.labels) k.tpane) t.tracks;
  (* Vertical grid + time labels *)
  if Model.has_data m then begin
    let ticks = Model.x_ticks m ~px_per_x:(pw /. d /. View.span_x v) ~min_px:84. in
    let base = Array.fold_left (fun a k -> Int.min a k.Ticks.weight) 3 ticks in
    let lines strong =
      C2d.stroke_style c (if strong then s.s_grid_strong else s.s_grid);
      C2d.begin_path c;
      Array.iter
        (fun k -> if (k.Ticks.weight > base) = strong then C2d.vline c (View.px v pr k.t) 0. pb)
        ticks;
      C2d.stroke c
    in
    lines false;
    lines true;
    C2d.text_align c s.center;
    let ly = pb +. (t.time_h *. d /. 2.) +. d in
    let current = ref (-1) in
    Array.iter
      (fun k ->
        let x = View.px v pr k.Ticks.t in
        let strong = k.weight > base in
        let slot = if strong then f_axis_bold else f_axis in
        if slot <> !current then begin
          set_font c t slot;
          C2d.fill_style c (if strong then s.s_text_strong else s.s_text);
          current := slot
        end;
        let half = measure t.bg_measure c slot k.label /. 2. in
        if x -. half > 0. && x +. half < pw then C2d.fill_text c k.label (Float.round x) ly)
      ticks
  end;
  if t.fp_on then draw_footprint t;
  draw_bricks t;
  (* Axis borders and pane separators *)
  C2d.stroke_style c s.s_border;
  C2d.begin_path c;
  C2d.vline c pw 0. h;
  List.iter (fun (p : pane) -> C2d.hline c 0. w (p.rect.top +. p.rect.height)) (panes t);
  C2d.stroke c

(* Footprint, in Canvas 2D on the background so it's the same for both
   backends. Per bar: a thin candle on the left, then a cell per row tinted
   by its delta (ask - bid), bid volume left of the middle and ask volume
   right of it, the busiest row (the bar's POC) outlined, diagonal
   imbalances in bold (ask at least 3x the bid a row below, or bid 3x the
   ask a row above), and the bar's delta underneath. Rows merge 1, 2, 5,
   10... ticks to stay at least 15 px tall. *)
and draw_footprint t =
  match Model.data t.model with
  | Model.Line _ -> ()
  | Model.Bars b when Bars.length b = 0 -> ()  (* a feed's first page hasn't arrived *)
  | Model.Bars b ->
      let c = t.bg_ctx and s = t.style and m = t.model and d = t.dpr and fp = t.footprint in
      let v = Model.view m and pr = Model.plot m in
      let py p = View.py v pr (Model.to_y m p) in
      let sx = pr.width /. (v.x1 -. v.x0) and tick = Footprint.tick fp in
      let tick_px = Float.abs (py (Bars.last_close b) -. py (Bars.last_close b +. tick)) in
      let merge = ref 1 and e = ref 0 in
      while float_of_int !merge *. tick_px < 15. *. d && !merge < 100_000_000 do
        incr e;
        merge := [| 1; 2; 5 |].(!e mod 3) * int_of_float (10. ** float_of_int (!e / 3))
      done;
      let step = float_of_int !merge *. tick in
      let half = Float.round (sx *. 0.45) and cw = Float.max (2. *. d) (Float.round (sx *. 0.06)) in
      let text_on = (2. *. half) -. cw >= 64. *. d in
      let gap = Float.max 1. (Float.floor d) in
      let i0, i1 = visible_bars t in
      C2d.clipped c pr (fun () ->
          C2d.text_baseline c s.middle;
          C2d.line_width c gap;
          for i = i0 to i1 - 1 do
            Footprint.fill fp b i ~merge:!merge;
            let n = Footprint.rows fp and r0 = Footprint.row0 fp in
            let x0 = View.px v pr (float_of_int i) -. half and x1 = View.px v pr (float_of_int i) +. half in
            let o = Bars.open_ b i and cl = Bars.close b i in
            (* Candle *)
            C2d.fill_style c (if cl >= o then s.s_up else s.s_down);
            let yh = py (Bars.high b i) and yl = py (Bars.low b i) in
            C2d.fill_rect c (Float.round (x0 +. (cw /. 2.) -. (gap /. 2.))) yh gap (yl -. yh);
            let yo = py (Float.max o cl) in
            C2d.fill_rect c x0 yo cw (Float.max gap (py (Float.min o cl) -. yo));
            (* Cells *)
            let left = x0 +. cw +. Float.round (3. *. d) in
            let mid = Float.round ((left +. x1) /. 2.) in
            let dmax = ref 0. and poc = ref 0 and delta = ref 0. in
            for k = 0 to n - 1 do
              let bd = Footprint.bid fp k and ak = Footprint.ask fp k in
              dmax := Float.max !dmax (Float.abs (ak -. bd));
              delta := !delta +. ak -. bd;
              if bd +. ak > Footprint.bid fp !poc +. Footprint.ask fp !poc then poc := k
            done;
            let y_of k = (Float.round (py (float_of_int (r0 + k + 1) *. step)), Float.round (py (float_of_int (r0 + k) *. step))) in
            for k = 0 to n - 1 do
              let bd = Footprint.bid fp k and ak = Footprint.ask fp k in
              if bd +. ak > 0. then begin
                let yt, yb = y_of k in
                let lvl = if !dmax > 0. then Int.min 7 (int_of_float (8. *. Float.abs (ak -. bd) /. !dmax)) else 0 in
                C2d.fill_style c (if ak >= bd then s.fp_up.(lvl) else s.fp_down.(lvl));
                C2d.fill_rect c left (yt +. gap) (x1 -. left) (yb -. yt -. gap);
                if k = !poc then begin
                  C2d.stroke_style c s.s_text_strong;
                  C2d.begin_path c;
                  C2d.rect c (left +. (gap /. 2.)) (yt +. (gap *. 1.5)) (x1 -. left -. gap) (yb -. yt -. (2. *. gap));
                  C2d.stroke c
                end
              end
            done;
            if text_on then begin
              let imb_bid k = k + 1 < n && Footprint.bid fp k >= 3. *. Float.max 1. (Footprint.ask fp (k + 1)) in
              let imb_ask k = k > 0 && Footprint.ask fp k >= 3. *. Float.max 1. (Footprint.bid fp (k - 1)) in
              let texts bold =
                set_font c t (if bold then f_axis_bold else f_axis);
                for k = 0 to n - 1 do
                  let yt, yb = y_of k in
                  let y = (yt +. yb) /. 2. in
                  if imb_bid k = bold then begin
                    C2d.fill_style c (if bold then s.s_down else s.s_text_strong);
                    C2d.text_align c s.right;
                    C2d.fill_text c (Text.compact (Footprint.bid fp k)) (mid -. (5. *. d)) y
                  end;
                  if imb_ask k = bold then begin
                    C2d.fill_style c (if bold then s.s_up else s.s_text_strong);
                    C2d.text_align c s.left;
                    C2d.fill_text c (Text.compact (Footprint.ask fp k)) (mid +. (5. *. d)) y
                  end
                done
              in
              texts false;
              texts true;
              C2d.text_align c s.center;
              C2d.fill_style c (if !delta >= 0. then s.s_up else s.s_down);
              C2d.fill_text c
                ((if !delta > 0. then "+" else "") ^ Text.compact !delta)
                mid (Float.round (snd (y_of 0)) +. (11. *. d))
            end
          done)

(* Kagi and point & figure, on the background like the footprint. Kagi:
   each segment a vertical line from its turn to its end, thick in the up
   colour where yang and thin in the down colour where yin, joined by
   horizontals. P&F: an X per box of a rising column, an O per box of a
   falling one; a solid bar per column when boxes are too small to draw. *)
and draw_bricks t =
  match (t.bricks, t.chart_style, Model.data t.model) with
  | Some bk, (Style.Kagi | Style.Point_figure), Model.Bars b when b == Bricks.bars bk ->
      let c = t.bg_ctx and s = t.style and m = t.model and d = t.dpr in
      let v = Model.view m and pr = Model.plot m in
      let py p = View.py v pr (Model.to_y m p) and px i = Float.round (View.px v pr (float_of_int i)) in
      let i0, i1 = visible_bars t in
      let i0 = Int.max 0 (i0 - 1) and i1 = Int.min (Bars.length b) (i1 + 1) in
      C2d.clipped c pr (fun () ->
          match t.chart_style with
          | Style.Kagi ->
              let thick = Float.max 2. (Float.round (2.5 *. d)) and thin = Float.max 1. (Float.floor d) in
              let piece x y0 y1 yang =
                let w = if yang then thick else thin in
                C2d.fill_style c (if yang then s.s_up else s.s_down);
                C2d.fill_rect c (x -. Float.floor (w /. 2.)) (Float.min y0 y1) w (Float.abs (y1 -. y0) +. w)
              in
              for i = i0 to i1 - 1 do
                let x = px i and yo = py (Bars.open_ b i) and yc = py (Bars.close b i) in
                let yang0 = Bricks.thick bk i and sw = Bricks.switch bk i in
                let yang1 = if Float.is_nan sw then yang0 else not yang0 in
                if Float.is_nan sw then piece x yo yc yang0
                else begin
                  piece x yo (py sw) yang0;
                  piece x (py sw) yc yang1
                end;
                if i + 1 < Bars.length b then begin
                  let w = if yang1 then thick else thin in
                  C2d.fill_style c (if yang1 then s.s_up else s.s_down);
                  C2d.fill_rect c x (yc -. Float.floor (w /. 2.)) (px (i + 1) -. x) w
                end
              done
          | _ ->
              let box = Bricks.box bk in
              let box_px = Float.abs (py 0. -. py box) and sx = pr.width /. (v.x1 -. v.x0) in
              let r = Float.floor (Float.min (sx *. 0.4) (box_px *. 0.42)) in
              C2d.line_width c (Float.max 1. (Float.round (1.5 *. d)));
              for i = i0 to i1 - 1 do
                let x = px i and o = Bars.open_ b i and cl = Bars.close b i in
                let up = cl > o in
                if r < 2.5 *. d then begin
                  C2d.fill_style c (if up then s.s_up else s.s_down);
                  let y0 = py (Float.max o cl +. (box /. 2.)) and y1 = py (Float.min o cl -. (box /. 2.)) in
                  C2d.fill_rect c (x -. r) y0 (Float.max 1. (2. *. r)) (y1 -. y0)
                end
                else begin
                  C2d.stroke_style c (if up then s.s_up else s.s_down);
                  C2d.begin_path c;
                  let k = int_of_float (Float.round (Float.abs (cl -. o) /. box)) in
                  for j = 0 to k do
                    let y = Float.round (py (Float.min o cl +. (float_of_int j *. box))) in
                    if up then begin
                      C2d.move_to c (x -. r) (y -. r);
                      C2d.line_to c (x +. r) (y +. r);
                      C2d.move_to c (x +. r) (y -. r);
                      C2d.line_to c (x -. r) (y +. r)
                    end
                    else begin
                      C2d.move_to c (x +. r) y;
                      ignore (Jsx.meth c "arc" [| Jsx.num x; Jsx.num y; Jsx.num r; Jsx.num 0.; Jsx.num 6.2832 |])
                    end
                  done;
                  C2d.stroke c
                end
              done)
  | _ -> ()

(* Rounded tag centred vertically on [y]; [`Left] puts its left edge at x. *)
and draw_label t ~x ~y ~align text ~bg ~fg =
  let c = t.ui_ctx and d = t.dpr in
  set_font c t f_tag;
  let tw = measure t.ui_measure c f_tag text in
  let pad = 6. *. d and hh = 20. *. d in
  let w = tw +. (2. *. pad) in
  let x0 = match align with `Left -> x | `Center -> x -. (w /. 2.) in
  let x0 = Float.max 0. (Float.min x0 (Jsx.fl t.ui "width" -. w)) in
  C2d.fill_style c bg;
  C2d.round_rect c x0 (Float.round (y -. (hh /. 2.))) w hh (3. *. d);
  C2d.fill_style c fg;
  C2d.text_align c t.style.left;
  C2d.text_baseline c t.style.middle;
  C2d.fill_text c text (x0 +. pad) (Float.round y +. (0.5 *. d))

(* Drawings, clipped to the price pane; handles on the selected one. *)
and draw_drawings t =
  if match t.drawings with [] -> false | _ -> true then begin
    let c = t.ui_ctx and s = t.style and m = t.model and d = t.dpr in
    let pr = Model.plot m in
    let n_pal = Array.length s.palette in
    C2d.clipped c pr (fun () ->
        C2d.line_width c (Float.max 1. d);
        set_font c t f_axis;
        C2d.text_align c s.left;
        C2d.text_baseline c s.middle;
        let seg x0 y0 x1 y1 =
          C2d.begin_path c;
          C2d.move_to c x0 y0;
          C2d.line_to c x1 y1;
          C2d.stroke c
        in
        List.iter
          (fun (dr : Drawing.t) ->
            C2d.stroke_style c s.s_line;
            List.iter
              (function
                | Drawing.Seg (x0, y0, x1, y1) -> seg x0 y0 x1 y1
                | Drawing.Box (x0, y0, x1, y1) ->
                    C2d.fill_style c s.s_draw_fill;
                    C2d.fill_rect c x0 y0 (x1 -. x0) (y1 -. y0);
                    C2d.begin_path c;
                    C2d.rect c x0 y0 (x1 -. x0) (y1 -. y0);
                    C2d.stroke c
                | Drawing.Band b ->
                    C2d.fill_style c s.bands.(b.index mod n_pal);
                    C2d.fill_rect c b.x0 (Float.min b.y0 b.y1) (b.x1 -. b.x0) (Float.abs (b.y1 -. b.y0))
                | Drawing.Level l ->
                    let col = s.palette.(l.index mod n_pal) in
                    C2d.stroke_style c col;
                    seg l.x0 l.y l.x1 l.y;
                    C2d.fill_style c col;
                    C2d.fill_text c
                      (Text.fixed 3 l.level ^ " (" ^ Ticks.format_number ~decimals:t.price_dec l.price ^ ")")
                      (l.x0 +. (4. *. d)) (l.y -. (7. *. d)))
              (Drawing.shapes m dr);
            let active =
              (match t.selected with Some x -> x == dr | None -> false)
              || match t.placing with Some x -> x == dr | None -> false
            in
            if active then
              Array.iter
                (fun (hx, hy) ->
                  C2d.circle c hx hy (4.5 *. d);
                  C2d.fill_style c s.s_bg;
                  C2d.fill c;
                  C2d.stroke_style c s.s_line;
                  C2d.stroke c)
                (Drawing.handles m dr))
          t.drawings)
  end

(* Draw [text] at x in the current font and return the x after it plus [gap]. *)
and legend_text t ~slot ~gap x y text =
  let c = t.ui_ctx in
  C2d.halo_text c ~halo:t.style.s_bg ~width:(4.5 *. t.dpr) text x y;
  x +. measure t.ui_measure c slot text +. gap

(* "NAME  v1  v2 ..." for a study at bar [i], each value in its line colour. *)
and study_legend t st ~x ~y ~i ~decimals =
  let c = t.ui_ctx and s = t.style and d = t.dpr in
  set_font c t f_value;
  C2d.fill_style c s.s_text;
  let x = legend_text t ~slot:f_value ~gap:(8. *. d) x y (Indicator.name st.ind) in
  let styles = Indicator.styles st.ind in
  ignore
    (Array.fold_left
       (fun (x, k) _ ->
         let v = if i >= 0 then Indicator.value st.ind k i else nan in
         (match styles.(k) with
         | Indicator.Line -> C2d.fill_style c s.palette.(output_color t st k)
         | Indicator.Histogram -> C2d.fill_style c (if v >= 0. then s.s_up else s.s_down));
         let text = if Float.is_nan v then "–" else Ticks.format_number ~decimals v in
         (legend_text t ~slot:f_value ~gap:(7. *. d) x y text, k + 1))
       (x, 0) styles)

(* "NAME  value" for a track at bar [i]: the last point up to the bar's
   end (for dots, only one inside the bar). *)
and track_legend t k ~x ~y ~i ~decimals =
  let c = t.ui_ctx and s = t.style and d = t.dpr in
  set_font c t f_value;
  C2d.fill_style c s.s_text;
  let x = legend_text t ~slot:f_value ~gap:(8. *. d) x y (Track.name k.tr) in
  let pts = Track.placed k.tr in
  let j = Series.upper_bound pts (Float_u.of_float (float_of_int i +. 0.5)) 0 (Series.length pts) - 1 in
  let dots = match Track.style k.tr with Track.Buys | Track.Sells -> true | Track.Line | Track.Step -> false in
  let v = if j >= 0 && ((not dots) || Series.x pts j >= float_of_int i -. 0.5) then Series.y pts j else nan in
  C2d.fill_style c
    (match Track.style k.tr with
    | Track.Buys -> s.s_up
    | Track.Sells -> s.s_down
    | Track.Line | Track.Step -> s.palette.(k.tcolor mod Array.length s.palette));
  ignore (legend_text t ~slot:f_value ~gap:0. x y (if Float.is_nan v then "–" else Ticks.format_number ~decimals v))

and draw_ui t =
  let c = t.ui_ctx and s = t.style and m = t.model and d = t.dpr in
  C2d.clear c (Jsx.fl t.ui "width") (Jsx.fl t.ui "height");
  if Model.has_data m then begin
    let v = Model.view m and pr = Model.plot m and vol = Model.volume_plot m in
    let pw = pr.width and ph = pr.height and pb = plot_bottom_px t in
    let n = Model.length m in
    let candles = Model.candles m in
    let fmt = Ticks.format_number ~decimals:t.price_dec in
    let tag_y = pb +. (t.time_h *. d /. 2.) +. d in
    (* The candle (possibly a merged group) holding bar [i]: its first and
       last bar. *)
    let group_of i =
      match Model.data m with
      | Model.Bars _ ->
          let g = Candles.group candles and org = Candles.origin candles in
          let start = ((i + org) land lnot (g - 1)) - org in
          (Int.max 0 start, Int.min (n - 1) (start + g - 1))
      | Model.Line _ -> (i, i)
    in
    let up_down up = if up then s.s_up else s.s_down in
    (* Last value line and tag *)
    let last = Model.last_value m in
    let ly = View.py v pr (Model.to_y m last) in
    if ly >= 0. && ly <= ph then begin
      let tag =
        match Model.data m with
        | Model.Line _ -> s.s_line
        | Model.Bars b -> up_down (Bars.last_close b >= Bars.open_ b (n - 1))
      in
      C2d.stroke_style c (match Model.data m with Model.Line _ -> s.s_line_dim | _ -> tag);
      C2d.line_width c d;
      C2d.set_dash c s.dash_last;
      C2d.begin_path c;
      C2d.hline c 0. pw ly;
      C2d.stroke c;
      C2d.set_dash c s.dash_none;
      draw_label t ~x:(pw +. (4. *. d)) ~y:ly ~align:`Left (price_text t last) ~bg:tag ~fg:s.s_white
    end;
    draw_drawings t;
    (* Scale toggles in the corner under the price axis. *)
    let cw = t.axis_w *. d /. 3. and ch = t.time_h *. d in
    set_font c t f_axis;
    C2d.text_align c s.center;
    C2d.text_baseline c s.middle;
    Array.iteri
      (fun k label ->
        let x = pw +. (float_of_int k *. cw) and y = pb +. 1. in
        if corner_on t k then begin
          C2d.fill_style c s.s_label_bg;
          C2d.round_rect c (x +. (2. *. d)) (y +. (5. *. d)) (cw -. (4. *. d)) (ch -. (10. *. d)) (3. *. d);
          C2d.fill_style c s.s_label_text
        end
        else C2d.fill_style c s.s_text;
        C2d.fill_text c label (Float.round (x +. (cw /. 2.))) (Float.round (y +. (ch /. 2.))))
      corner_labels;
    (* Crosshair: vertical through every pane, horizontal in the pane under
       the pointer, labelled on that pane's scale. *)
    let show = match t.drag with No_drag | Pan _ -> t.hover | _ -> false in
    let synced = ref (-1) in
    let hovered =
      if not show then begin
        t.hover_time <- nan;
        (* Another chart's crosshair, at the bar holding its time. *)
        let x = Model.x_of_time m t.sync_time in
        let i = match Model.data m with Model.Bars _ -> int_of_float (Float.floor x) | Model.Line _ -> Model.nearest m x in
        if (not (Float.is_nan x)) && i >= 0 && i < n then begin
          synced := i;
          let cx = View.px v pr (Model.x_at m i) in
          if cx >= 0. && cx <= pw then begin
            C2d.stroke_style c s.s_crosshair;
            C2d.line_width c d;
            C2d.set_dash c s.dash_cross;
            C2d.begin_path c;
            C2d.vline c cx 0. pb;
            C2d.stroke c;
            C2d.set_dash c s.dash_none;
            draw_label t ~x:cx ~y:tag_y ~align:`Center
              (Ticks.format_time ~with_time:(Model.interval m < 86400.) (Model.time_at m i))
              ~bg:s.s_label_bg ~fg:s.s_label_text
          end
        end;
        -1
      end
      else begin
        let i = Model.nearest m (View.x_of_px v pr (px_of_css t t.mx)) in
        let first, last = group_of i in
        t.hover_time <- Model.time_at m first;
        let x = (Model.x_at m first +. Model.x_at m last) /. 2. in
        let cx = View.px v pr x and cy = px_of_css t t.my in
        let cx_in = cx >= 0. && cx <= pw in
        C2d.stroke_style c s.s_crosshair;
        C2d.line_width c d;
        C2d.set_dash c s.dash_cross;
        C2d.begin_path c;
        if cx_in then C2d.vline c cx 0. pb;
        C2d.hline c 0. pw cy;
        C2d.stroke c;
        C2d.set_dash c s.dash_none;
        (match Model.data m with
        | Model.Line sr ->
            let py = View.py v pr (Model.to_y m (Series.y sr i)) in
            if cx_in && py >= 0. && py <= ph then begin
              C2d.circle c cx py (4.5 *. d);
              C2d.fill_style c s.s_line;
              C2d.fill c;
              C2d.line_width c (2. *. d);
              C2d.stroke_style c s.s_bg;
              C2d.stroke c
            end
        | Model.Bars _ -> ());
        let within (r : View.rect) = cy >= r.top && cy <= r.top +. r.height && r.height > 0. in
        let axis_text =
          if within pr then price_text t (Model.of_y m (View.y_of_px v pr cy))
          else if within vol then
            Text.compact (Candles.volume_top candles *. (vol.top +. vol.height -. cy) /. vol.height)
          else
            match List.find_opt (fun st -> match st.pane with Some p -> within p.rect | None -> false) t.studies with
            | Some { pane = Some p; _ } ->
                Ticks.format_number ~decimals:(Int.max 2 (p.ticks.decimals + 1)) (View.y_of_px p.yv p.rect cy)
            | _ -> (
                match List.find_opt (fun k -> match k.tpane with Some p -> within p.rect | None -> false) t.tracks with
                | Some { tpane = Some p; _ } ->
                    Ticks.format_number ~decimals:(Int.max 2 (p.ticks.decimals + 1)) (View.y_of_px p.yv p.rect cy)
                | _ -> "")
        in
        if axis_text <> "" then
          draw_label t ~x:(pw +. (4. *. d)) ~y:cy ~align:`Left axis_text ~bg:s.s_label_bg
            ~fg:s.s_label_text;
        if cx_in then
          draw_label t ~x:cx ~y:tag_y ~align:`Center
            (Ticks.format_time ~with_time:(Model.interval m < 86400.) (Model.time_at m first))
            ~bg:s.s_label_bg ~fg:s.s_label_text;
        i
      end
    in
    if hovered <> t.last_hover then begin
      t.last_hover <- hovered;
      t.on_hover hovered
    end;
    (* Legend: name, value(s), change *)
    let i = if hovered >= 0 then hovered else if !synced >= 0 then !synced else n - 1 in
    let yy = 18. *. d in
    C2d.text_baseline c s.middle;
    C2d.text_align c s.left;
    set_font c t f_name;
    C2d.fill_style c s.s_text_strong;
    let x = legend_text t ~slot:f_name ~gap:(10. *. d) (14. *. d) yy t.name in
    set_font c t f_value;
    let change x chg base =
      let pct = if base <> 0. then 100. *. chg /. base else 0. in
      let sign = if chg >= 0. then "+" else "" in
      C2d.fill_style c (up_down (chg >= 0.));
      ignore
        (legend_text t ~slot:f_value ~gap:0. x yy
           (sign ^ fmt chg ^ " (" ^ sign ^ Text.fixed 2 pct ^ "%)"))
    in
    match Model.data m with
    | Model.Line sr ->
        let i0 = Int.min (n - 1) (Series.lower_bound sr (Float_u.of_float v.x0) 0 n) in
        let y = Series.y sr i and y0 = Series.y sr i0 in
        let x = legend_text t ~slot:f_value ~gap:(8. *. d) x yy (fmt y) in
        change x (y -. y0) y0
    | Model.Bars b ->
        let first, _ = group_of i in
        let op = Candles.group_open candles i and cl = Candles.group_close candles i in
        let prev = if first > 0 then Bars.close b (first - 1) else op in
        let col = up_down (cl >= op) in
        let field x label value =
          C2d.fill_style c s.s_text;
          let x = legend_text t ~slot:f_value ~gap:(3. *. d) x yy label in
          C2d.fill_style c col;
          legend_text t ~slot:f_value ~gap:(9. *. d) x yy (fmt value)
        in
        let x = field x "O" op in
        let x = field x "H" (Candles.group_high candles i) in
        let x = field x "L" (Candles.group_low candles i) in
        let x = field x "C" cl in
        change x (cl -. prev) prev;
        (* Overlays, one row each under the price legend. *)
        let row = ref 1 in
        List.iter
          (fun st ->
            match st.pane with
            | None ->
                study_legend t st ~x:(14. *. d) ~y:(yy +. (float_of_int !row *. 18. *. d)) ~i
                  ~decimals:t.price_dec;
                incr row
            | Some p ->
                if p.rect.height > 24. *. d then
                  study_legend t st ~x:(14. *. d) ~y:(p.rect.top +. (12. *. d)) ~i
                    ~decimals:(Int.max 2 (p.ticks.decimals + 1)))
          t.studies;
        if tracks_on t then
          List.iter
            (fun k ->
              match k.tpane with
              | None ->
                  track_legend t k ~x:(14. *. d) ~y:(yy +. (float_of_int !row *. 18. *. d)) ~i
                    ~decimals:t.price_dec;
                  incr row
              | Some p ->
                  if p.rect.height > 24. *. d then
                    track_legend t k ~x:(14. *. d) ~y:(p.rect.top +. (12. *. d)) ~i
                      ~decimals:(Int.max 2 (p.ticks.decimals + 1)))
            t.tracks;
        if vol.height > 20. *. d then begin
          let vy = vol.top +. (12. *. d) in
          C2d.fill_style c s.s_text;
          let x = legend_text t ~slot:f_value ~gap:(5. *. d) (14. *. d) vy "Vol" in
          C2d.fill_style c col;
          ignore (legend_text t ~slot:f_value ~gap:0. x vy (Text.compact (Candles.group_volume candles i)))
        end
  end

(* ---- Layout ---- *)

let size_canvas t cv =
  Jsx.set cv "width" (Jsx.int (int_of_float (Float.round (t.css_w *. t.dpr))));
  Jsx.set cv "height" (Jsx.int (int_of_float (Float.round (t.css_h *. t.dpr))));
  Jsx.style cv "width" (Text.fixed 2 t.css_w ^ "px");
  Jsx.style cv "height" (Text.fixed 2 t.css_h ^ "px")

let layout t =
  t.css_w <- Float.max 50. (Jsx.fl t.root "clientWidth");
  t.css_h <- Float.max 50. (Jsx.fl t.root "clientHeight");
  let dpr = Float.max 1. (Jsx.fl Jsx.window "devicePixelRatio") in
  if dpr <> t.dpr then begin
    t.dpr <- dpr;
    restyle t
  end;
  size_canvas t t.bg;
  size_canvas t t.series_canvas;
  size_canvas t t.ui;
  Frame.mark t.fr dirty_ui;
  invalidate t

let new_layer () =
  let cv = Jsx.el "canvas" in
  List.iter (fun (k, v) -> Jsx.style cv k v)
    [ ("position", "absolute"); ("left", "0"); ("top", "0"); ("display", "block") ];
  cv

(* ---- Renderer selection ---- *)

let reset_stats t =
  let s = t.stats in
  List.iter Stats.clear [ s.work; s.geom; s.series; s.axes; s.overlay; s.interval ]

let set_renderer ?(on_ready = fun (_ : renderer_kind) -> ()) t kind =
  let cv = new_layer () in
  Jsx.style cv "pointerEvents" "none";
  let install backend kind =
    (match t.backend with Gpu g -> Gpu.destroy g | _ -> ());
    ignore (Jsx.call t.root "insertBefore" [| cv; t.ui |]);
    Jsx.remove t.series_canvas;
    t.series_canvas <- cv;
    t.backend <- backend;
    t.kind <- kind;
    size_canvas t cv;
    reset_stats t;
    invalidate t;
    on_ready kind
  in
  match kind with
  | Canvas2d -> install (C2d (C2d.get cv)) Canvas2d
  | Webgpu ->
      Gpu.create cv (function
        | Ok g -> install (Gpu g) Webgpu
        | Error e ->
            Jsx.log (Jsx.str ("tradecaml: WebGPU unavailable (" ^ e ^ "), using Canvas 2D"));
            install (C2d (C2d.get cv)) Canvas2d)

(* ---- Input ---- *)

(* What the pointer (CSS px) is over. Separators are 3 px either side of
   the line under each pane but the last. *)
let region t x y =
  let d = t.dpr in
  let ps = Array.of_list (panes t) in
  let sep = ref (-1) in
  for k = 0 to Array.length ps - 2 do
    let r = ps.(k).rect in
    if Float.abs (y -. ((r.top +. r.height +. 0.5) /. d)) <= 3. then sep := k
  done;
  let pr = Model.plot t.model in
  if y > plot_bottom_css t && x > plot_right_css t then
    `Corner (Int.max 0 (Int.min 2 (int_of_float ((x -. plot_right_css t) /. (t.axis_w /. 3.)))))
  else if y > plot_bottom_css t then `Time_axis
  else if !sep >= 0 then `Separator !sep
  else if x > plot_right_css t then
    if y *. d <= pr.top +. pr.height then `Price_axis else `Other_axis
  else `Plot

let in_plot = function `Plot -> true | _ -> false

let toggle_corner t k =
  let m = t.model in
  (match k with
  | 0 -> Model.set_scale m (match Model.scale m with Model.Percent -> Model.Linear | _ -> Model.Percent)
  | 1 -> Model.set_scale m (match Model.scale m with Model.Log -> Model.Linear | _ -> Model.Log)
  | _ -> Model.set_autoscale m (not (Model.autoscale m)));
  Frame.mark t.fr dirty_ui;
  invalidate t

(* Move the separator under pane [above] by [dy] device px, keeping both
   neighbours at least 24 CSS px tall. *)
let resize_panes t ~above dy =
  let ps = Array.of_list (panes t) in
  if above + 1 < Array.length ps then begin
    let a = ps.(above) and b = ps.(above + 1) in
    let min_h = 24. *. t.dpr in
    let dy = Float.max (min_h -. a.rect.height) (Float.min (b.rect.height -. min_h) dy) in
    let h = a.rect.height +. b.rect.height in
    if h > 0. then begin
      let dw = dy /. h *. (a.weight +. b.weight) in
      a.weight <- a.weight +. dw;
      b.weight <- b.weight -. dw
    end
  end

let set_cursor t c = Jsx.style t.ui "cursor" c

let record_sample t ts x =
  let k = t.sample_i land 7 in
  t.samples_t.(k) <- ts;
  t.samples_x.(k) <- x;
  t.sample_i <- t.sample_i + 1

(* Average velocity over the last ~80 ms of movement. *)
let release_velocity t now =
  let n = Int.min 8 t.sample_i in
  if n < 2 then 0.
  else begin
    let last = (t.sample_i - 1) land 7 in
    if now -. t.samples_t.(last) > 60. then 0.
    else begin
      let best = ref last in
      for j = 1 to n - 1 do
        let k = (t.sample_i - 1 - j) land 7 in
        if t.samples_t.(last) -. t.samples_t.(k) <= 80. then best := k
      done;
      let dt = t.samples_t.(last) -. t.samples_t.(!best) in
      if dt < 8. then 0. else (t.samples_x.(last) -. t.samples_x.(!best)) /. dt
    end
  end

(* ---- Drawing interaction ---- *)

let in_price t y_css =
  let pr = Model.plot t.model in
  let y = y_css *. t.dpr in
  y >= pr.top && y <= pr.top +. pr.height

let drawing_hit t x y =
  Drawing.hit t.model t.drawings ~x:(px_of_css t x) ~y:(px_of_css t y) ~tol:(5. *. t.dpr)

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

(* The default view: the latest bars at a readable width, or all of a line. *)
let reset_view t = Model.show_last t.model t.default_bars

let install_input t =
  let ui = t.ui in
  let pos e =
    let r = Jsx.call ui "getBoundingClientRect" [||] in
    (Jsx.fl e "clientX" -. Jsx.fl r "left", Jsx.fl e "clientY" -. Jsx.fl r "top")
  in
  Jsx.listen ui "pointerdown" (fun e ->
      let x, y = pos e in
      ignore (Jsx.call ui "setPointerCapture" [| Jsx.get e "pointerId" |]);
      t.vel <- 0.;
      t.mx <- x;
      t.my <- y;
      t.sample_i <- 0;
      record_sample t (Jsx.now ()) x;
      (match region t x y with
      | `Plot when in_price t y && (Option.is_some t.tool || Option.is_some t.placing) -> place t x y
      | `Plot -> (
          match (if in_price t y then drawing_hit t x y else None) with
          | Some h ->
              let d, handle = match h with Drawing.Handle (d, k) -> (d, k) | Drawing.Body d -> (d, -1) in
              t.selected <- Some d;
              t.drawn_at <- Jsx.now ();
              t.drag <-
                Move { d; handle; a0 = Drawing.copy d.a; b0 = Drawing.copy d.b; sx = px_of_css t x;
                       sy = px_of_css t y }
          | None ->
              t.selected <- None;
              t.drag <- Pan { lx = x; ly = y };
              set_cursor t "grabbing")
      | `Price_axis -> t.drag <- Scale_y { ly = y }
      | `Other_axis -> ()
      | `Corner k -> toggle_corner t k
      | `Separator k -> t.drag <- Resize { above = k; ly = y }
      | `Time_axis -> t.drag <- Scale_x { lx = x });
      Frame.mark t.fr dirty_ui;
      request t);
  Jsx.listen ui "pointermove" (fun e ->
      let x, y = pos e in
      t.mx <- x;
      t.my <- y;
      let plot = Model.plot t.model in
      (match t.drag with
      | No_drag ->
          let r = region t x y in
          t.hover <- in_plot r;
          (match t.placing with Some d -> Drawing.set d.b (point_at t x y) | None -> ());
          set_cursor t
            (match r with
            | `Plot ->
                if Option.is_none t.tool && in_price t y && Option.is_some (drawing_hit t x y) then "pointer"
                else "crosshair"
            | `Price_axis -> "ns-resize" | `Time_axis -> "ew-resize"
            | `Separator _ -> "row-resize" | `Other_axis -> "default" | `Corner _ -> "pointer")
      | Move mv ->
          if mv.handle >= 0 then
            Drawing.set (if mv.handle = 0 then mv.d.a else mv.d.b) (point_at t x y)
          else begin
            let v = Model.view t.model and x1 = px_of_css t x and y1 = px_of_css t y in
            Drawing.translate t.model mv.d ~a0:mv.a0 ~b0:mv.b0
              ~dx:(View.x_of_px v plot x1 -. View.x_of_px v plot mv.sx)
              ~dy:(View.y_of_px v plot y1 -. View.y_of_px v plot mv.sy)
          end
      | Resize r ->
          resize_panes t ~above:r.above ((y -. r.ly) *. t.dpr);
          r.ly <- y;
          Frame.mark t.fr dirty_geom
      | Pan p ->
          record_sample t (Jsx.now ()) x;
          Model.pan_px t.model ((x -. p.lx) *. t.dpr);
          if not (Model.autoscale t.model) then Model.pan_y_px t.model ((y -. p.ly) *. t.dpr);
          p.lx <- x;
          p.ly <- y;
          Frame.mark t.fr dirty_geom
      | Scale_y s ->
          Model.zoom_y_at t.model ~py:(plot.height /. 2.) ~factor:(exp ((y -. s.ly) *. 0.006));
          s.ly <- y;
          Frame.mark t.fr dirty_geom
      | Scale_x s ->
          Model.zoom_x_at t.model ~px:plot.width ~factor:(exp (-.(x -. s.lx) *. 0.005));
          s.lx <- x;
          Frame.mark t.fr dirty_geom);
      Frame.mark t.fr dirty_ui;
      request t);
  let up e =
    (match t.drag with
    | Pan _ ->
        let v = release_velocity t (Jsx.now ()) in
        if Float.abs v > 0.15 then begin
          t.vel <- v;
          t.last_ts <- Jsx.now ()
        end
    | Move _ -> t.on_drawings ()
    | _ -> ());
    t.drag <- No_drag;
    let x, y = pos e in
    t.hover <- in_plot (region t x y);
    set_cursor t (if t.hover then "crosshair" else "default");
    Frame.mark t.fr dirty_ui;
    request t
  in
  Jsx.listen ui "pointerup" up;
  Jsx.listen ui "pointercancel" up;
  Jsx.listen ui "pointerleave" (fun _ ->
      if (match t.drag with No_drag -> true | _ -> false) then begin
        t.hover <- false;
        Frame.mark t.fr dirty_ui;
        request t
      end);
  Jsx.listen ~passive:false ui "wheel" (fun e ->
      ignore (Jsx.call e "preventDefault" [||]);
      let x, _ = pos e in
      let scale = match Jsx.to_int (Jsx.get e "deltaMode") with 1 -> 16. | 2 -> t.css_h | _ -> 1. in
      let dx = Jsx.fl e "deltaX" *. scale and dy = Jsx.fl e "deltaY" *. scale in
      t.vel <- 0.;
      if Jsx.to_bool (Jsx.get e "ctrlKey") then
        Model.zoom_x_at t.model ~px:(x *. t.dpr) ~factor:(exp (dy *. 0.012))
      else if Float.abs dx > Float.abs dy then Model.pan_px t.model (-.dx *. t.dpr)
      else Model.zoom_x_at t.model ~px:(x *. t.dpr) ~factor:(exp (dy *. 0.0022));
      Frame.mark t.fr dirty_ui;
      invalidate t);
  Jsx.listen ui "dblclick" (fun e ->
      let x, y = pos e in
      (* Not when the clicks were drawing: placing two points quickly or
         grabbing a drawing would otherwise reset the view. *)
      let drawing = Jsx.now () -. t.drawn_at < 600. || Option.is_some t.tool in
      (match region t x y with
      | `Price_axis -> Model.set_autoscale t.model true
      | `Corner _ -> ()
      | _ -> if not drawing then reset_view t);
      invalidate t);
  Jsx.listen ~passive:false t.root "keydown" (fun e ->
      let w = (Model.plot t.model).width in
      let handled =
        match Jsx.to_string (Jsx.get e "key") with
        | "ArrowLeft" -> Model.pan_px t.model (w *. 0.1); true
        | "ArrowRight" -> Model.pan_px t.model (-.w *. 0.1); true
        | "ArrowUp" | "+" | "=" -> Model.zoom_x_at t.model ~px:w ~factor:0.8; true
        | "ArrowDown" | "-" -> Model.zoom_x_at t.model ~px:w ~factor:1.25; true
        | "Home" | "0" -> reset_view t; true
        | "Delete" | "Backspace" -> (
            match t.selected with Some d -> remove_drawing t d; Frame.mark t.fr dirty_ui; true | None -> false)
        | "Escape" ->
            (match t.placing with Some d -> remove_drawing t d | None -> ());
            if Option.is_some t.tool then end_tool t;
            t.selected <- None;
            Frame.mark t.fr dirty_ui;
            true
        | _ -> false
      in
      if handled then begin
        ignore (Jsx.call e "preventDefault" [||]);
        invalidate t
      end);
  let ro = Jsx.new_ (Jsx.get Jsx.global "ResizeObserver") [| Jsx.fn1 (fun _ -> layout t) |] in
  ignore (Jsx.call ro "observe" [| t.root |]);
  t.observer <- ro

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
  let root = Jsx.el "div" in
  List.iter (fun (k, v) -> Jsx.style root k v)
    [ ("position", "relative"); ("width", "100%"); ("height", "100%"); ("overflow", "hidden");
      ("outline", "none"); ("touchAction", "none"); ("userSelect", "none") ];
  Jsx.set root "tabIndex" (Jsx.int 0);
  Jsx.append_child parent root;
  let bg = new_layer () and sc = new_layer () and ui = new_layer () in
  List.iter (Jsx.append_child root) [ bg; sc; ui ];
  let mk () = Stats.create 1200 in
  let model = Model.create_data data in
  let t =
    {
      root; bg; bg_ctx = C2d.get bg; series_canvas = sc; backend = Pending; kind = renderer;
      ui; ui_ctx = C2d.get ui; model; source = model; brick_model = Model.create_data (Model.Bars (Bars.create ()));
      bricks = None; brick_src = Bars.create (); theme;
      style = make_style theme 1.; name; on_hover = ignore; last_hover = -1;
      sync_time = nan; hover_time = nan; on_view = ignore; seen_x0 = nan; seen_x1 = nan; quiet_view = false;
      bg_measure = C2d.measure_cache (); ui_measure = C2d.measure_cache ();
      css_w = 0.; css_h = 0.; dpr = 1.; axis_w = 64.; time_h = 28.;
      y_ticks = { Ticks.step = nan; decimals = 0; values = [||] }; y_labels = [||];
      y_pos = [||]; y_base = nan; price_dec = 2;
      fr = Frame.create (); animating = false;
      mx = 0.; my = 0.; hover = false; drag = No_drag;
      samples_t = Array.make 8 0.; samples_x = Array.make 8 0.; sample_i = 0; vel = 0.;
      last_ts = 0.;
      stats = { work = mk (); geom = mk (); series = mk (); axes = mk (); overlay = mk ();
                interval = mk () };
      prev_frame = 0.; observer = Jsx.null; default_bars;
      price_pane = new_pane ~rect:(Model.plot model) ~yv:(Model.view model) 1.;
      volume_pane = new_pane ~rect:(Model.volume_plot model) 0.22;
      studies = []; tracks = []; all_plot = View.rect (); track_dots = false; next_color = 0;
      drawings = []; selected = None; tool = None; placing = None; magnet = false;
      on_tool = ignore; on_drawings = ignore; drawn_at = neg_infinity;
      session = None; on_feed = ignore;
      chart_style = Style.Candles; vp = false; profile = Profile.out (); sessions = Sessions.out (); markers = Float.Array.create 1024; n_markers = 0; book = None;
      footprint = Footprint.create (); fp_on = false;
      bubbles = Float.Array.create 1024; n_bubbles = 0; ladder = Float.Array.create 1024; n_ladder = 0;
      heat_level = 0; heat_canvas = Jsx.el "canvas"; derived = Style.derived (); main_lod = Lod.out ();
    }
  in
  Frame.mark t.fr (dirty_geom lor dirty_ui);
  Frame.set_draw t.fr (fun ts -> frame t ts);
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

let destroy t =
  ignore (Jsx.call t.observer "disconnect" [||]);
  (match t.backend with Gpu g -> Gpu.destroy g | _ -> ());
  t.backend <- Pending;
  Frame.clear_drivers t.fr;
  Jsx.remove t.root

let model t = t.model
let source t = t.source
let kind t = t.kind
let theme t = t.theme
let stats t = t.stats

let set_theme t th =
  t.theme <- th;
  restyle t;
  Frame.mark t.fr dirty_ui;
  invalidate t

let set_name t name =
  t.name <- name;
  Frame.mark t.fr dirty_ui;
  request t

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
    Frame.mark t.fr dirty_ui;
    request t
  end

let data_changed t ~prev_last_x =
  Model.follow_from t.source ~prev_last_x;
  Frame.mark t.fr dirty_ui;
  invalidate t

let set_series t s =
  Model.set_series t.source s;
  Frame.mark t.fr dirty_ui;
  invalidate t

let disconnect t =
  Option.iter Feed.close t.session;
  t.session <- None

let set_bars t b =
  disconnect t;
  Model.set_data t.source (Model.Bars b);
  reset_view t;
  warm_later t;
  Frame.mark t.fr dirty_ui;
  invalidate t

let append_bar t ~time ~open_ ~high ~low ~close ~volume =
  Model.append_bar t.source ~time ~open_ ~high ~low ~close ~volume;
  Frame.mark t.fr dirty_ui;
  invalidate t

let tick t ~price ~volume =
  Model.tick t.source ~price ~volume;
  Frame.mark t.fr dirty_ui;
  invalidate t

let reset t =
  reset_view t;
  invalidate t

(* ---- Data feed ---- *)

let connect t feed ~symbol ~interval =
  if not (is_bars t) then invalid_arg "Chart.connect: feeds need a candle chart";
  disconnect t;
  let s = Feed.session feed t.source in
  Feed.set_on_event s (fun ev ->
      (match ev with
      | Feed.Loading -> ()
      | Feed.Loaded ->
          t.name <- Feed.symbol s ^ " · " ^ Interval.label (Feed.interval s);
          t.selected <- None;
          reset_view t;
          warm_later t
      | Feed.Prepended _ | Feed.Live -> ());
      Frame.mark t.fr dirty_ui;
      invalidate t;
      t.on_feed ev);
  t.session <- Some s;
  Feed.load s ~symbol ~interval

let reload t f =
  match t.session with
  | Some s -> f s
  | None -> invalid_arg "Chart: no feed connected"

let set_symbol t symbol = reload t (fun s -> Feed.load s ~symbol ~interval:(Feed.interval s))
let set_interval t interval = reload t (fun s -> Feed.load s ~symbol:(Feed.symbol s) ~interval)
let session t = t.session
let set_on_feed_event t f = t.on_feed <- f

(* ---- Indicators ---- *)

let add_indicator t spec =
  if not (is_bars t) then invalid_arg "Chart.add_indicator: indicators need a candle chart";
  let ind = Indicator.create spec in
  let n_out = Array.length (Indicator.output_names ind) in
  let st =
    { ind; color = t.next_color; lods = Array.init n_out (fun _ -> Lod.out ());
      hist = Histogram.out ();
      pane = (if Indicator.overlay ind then None else Some (new_pane 0.3)) }
  in
  t.next_color <- t.next_color + n_out;
  t.studies <- t.studies @ [ st ];
  Frame.mark t.fr dirty_ui;
  invalidate t;
  ind

let remove_indicator t ind =
  t.studies <- List.filter (fun st -> st.ind != ind) t.studies;
  Frame.mark t.fr dirty_ui;
  invalidate t

let indicators t = List.map (fun st -> st.ind) t.studies

(* ---- Tracks ---- *)

let add_track t tr =
  if not (is_bars t) then invalid_arg "Chart.add_track: tracks need a candle chart";
  if not (List.exists (fun k -> k.tr == tr) t.tracks) then begin
    let k = { tr; tcolor = t.next_color; tpane = (if Track.overlay tr then None else Some (new_pane 0.3)) } in
    t.next_color <- t.next_color + 1;
    t.tracks <- t.tracks @ [ k ];
    Frame.mark t.fr dirty_ui;
    invalidate t
  end

let remove_track t tr =
  t.tracks <- List.filter (fun k -> k.tr != tr) t.tracks;
  Frame.mark t.fr dirty_ui;
  invalidate t

let tracks t = List.map (fun k -> k.tr) t.tracks

(* ---- Drawings ---- *)

let set_tool t k =
  (match t.placing with Some d -> remove_drawing t d | None -> ());
  t.placing <- None;
  t.tool <- k;
  t.selected <- None;
  Frame.mark t.fr dirty_ui;
  request t

let tool t = t.tool
let set_magnet t b = t.magnet <- b
let magnet t = t.magnet
let drawings t = t.drawings

let set_drawings t ds =
  t.drawings <- ds;
  t.selected <- None;
  t.placing <- None;
  Frame.mark t.fr dirty_ui;
  request t

let set_on_tool t f = t.on_tool <- f
let set_on_drawings_change t f = t.on_drawings <- f

(* ---- Bar style ---- *)

let chart_style t = t.chart_style

let set_chart_style t s =
  if not (is_bars t) then invalid_arg "Chart.set_chart_style: styles are for candle charts";
  t.chart_style <- s;
  Model.set_autoscale t.model true;
  Frame.mark t.fr dirty_ui;
  invalidate t

(* ---- Price scale ---- *)

let volume_profile t = t.vp

let set_volume_profile t on =
  if not (is_bars t) then invalid_arg "Chart.set_volume_profile: candle charts only";
  t.vp <- on;
  invalidate t

let scale t = Model.scale t.model

let set_scale t s =
  Model.set_scale t.model s;
  Frame.mark t.fr dirty_ui;
  invalidate t

let append t x y =
  Model.append t.source x y;
  Frame.mark t.fr dirty_ui;
  invalidate t

let set_last t y =
  Model.set_last t.source y;
  Frame.mark t.fr dirty_ui;
  invalidate t

let fit t =
  Model.fit t.model;
  invalidate t

let add_driver t f = Frame.add_driver t.fr (fun ts -> f t ts)
let render_now t = Frame.draw_now t.fr (Jsx.now ())

let set_pointer t ~x ~y ~hover =
  t.mx <- x;
  t.my <- y;
  t.hover <- hover;
  Frame.mark t.fr dirty_ui;
  request t

let plot_size_css t = (plot_right_css t, plot_bottom_css t)
