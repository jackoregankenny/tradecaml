(* Demo and in-browser benchmark for the tradecaml chart.

   URL parameters: type (candles|line), n (bars or points), renderer
   (webgpu|canvas), theme (dark|light), ind (comma-separated indicator ids,
   e.g. sma20,rsi14; empty for none), bench (1 to run the scripted
   benchmark on load), mm (1 for a toy market maker's fills, inventory and
   P&L as tracks). *)

open Tradecaml
open Tradecaml_web

let by_id id = Jsx.call Jsx.document "getElementById" [| Jsx.str id |]
let set_text e s = Jsx.set e "textContent" (Jsx.str s)
let set_html e s = Jsx.set e "innerHTML" (Jsx.str s)

let param name =
  let search = Jsx.get (Jsx.get Jsx.window "location") "search" in
  let p = Jsx.new_ (Jsx.get Jsx.global "URLSearchParams") [| search |] in
  let v = Jsx.call p "get" [| Jsx.str name |] in
  if Jsx.is_nullish v then None else Some (Jsx.to_string v)

let prefers_dark () =
  let mq = Jsx.call Jsx.window "matchMedia" [| Jsx.str "(prefers-color-scheme: dark)" |] in
  Jsx.to_bool (Jsx.get mq "matches")

let theme_of = function "light" -> Theme.light | _ -> Theme.dark

let apply_page_theme (th : Theme.t) =
  let html = Jsx.get Jsx.document "documentElement" in
  Jsx.set (Jsx.get html "dataset") "theme" (Jsx.str th.name)

let candles_mode = ref true

(* Synthetic data and how long it took to make (generation includes
   building the bars for candles). *)
let build_data n =
  let t0 = Jsx.now () in
  let d =
    if !candles_mode then Model.Bars (Gen.bars n)
    else
      let xs, ys = Gen.walk n in
      Model.Line (Series.of_arrays xs ys)
  in
  (d, Jsx.now () -. t0)

let set_data c = function
  | Model.Bars b -> Chart.set_bars c b
  | Model.Line s -> Chart.set_series c s

(* One live update: a trade in the forming bar, or a new point. *)
let live_step c r ~new_point =
  match Model.data (Chart.source c) with
  | Model.Bars b ->
      let p = Bars.last_close b in
      if new_point then
        Chart.append_bar c ~time:(Bars.last_time b +. 60.) ~open_:p ~high:p ~low:p ~close:p ~volume:0.
      else
        Chart.tick c ~price:(Gen.tick r ~last:p ~vol:0.0004) ~volume:(Float.round (Gen.next r *. 40.))
  | Model.Line s ->
      let y = Gen.tick r ~last:(Series.last_y s) ~vol:0.00025 in
      if new_point then Chart.append c (Series.last_x s +. 60.) y else Chart.set_last c y

let ms v = if Float.is_nan v then "–" else Text.fixed 2 v
let ms3 v = if Float.is_nan v then "null" else Text.fixed 4 v
let count n = Ticks.format_number ~decimals:0 (float_of_int n)
let p3 (s : Frame_stats.summary) = ms s.p50 ^ "/" ^ ms s.p95 ^ "/" ^ ms s.p99

(* ---- Indicators menu ---- *)

let indicator_choices =
  Indicator.
    [ ("sma20", "SMA 20", Sma 20); ("ema50", "EMA 50", Ema 50); ("bb20", "Bollinger 20, 2", Bollinger (20, 2.));
      ("vwap", "VWAP", Vwap); ("rsi14", "RSI 14", Rsi 14); ("macd", "MACD 12, 26, 9", Macd (12, 26, 9)) ]

let default_indicators = [ "sma20"; "ema50"; "rsi14"; "macd" ]

let setup_indicators chart =
  let active = Hashtbl.create 8 in
  let toggle id spec on =
    match (Hashtbl.find_opt active id, on) with
    | None, true -> Hashtbl.replace active id (Chart.add_indicator chart spec)
    | Some ind, false ->
        Chart.remove_indicator chart ind;
        Hashtbl.remove active id
    | _ -> ()
  in
  let wanted =
    match param "ind" with
    | Some s -> String.split_on_char ',' s
    | None -> default_indicators
  in
  set_html (by_id "ind-list")
    (String.concat ""
       (List.map
          (fun (id, label, _) ->
            "<label><input type=\"checkbox\" id=\"ind-" ^ id ^ "\""
            ^ (if List.mem id wanted then " checked" else "")
            ^ "> " ^ label ^ "</label>")
          indicator_choices)
     ^ "<label><input type=\"checkbox\" id=\"ind-vp\""
     ^ (if List.mem "vp" wanted then " checked" else "")
     ^ "> Volume profile (visible range)</label>");
  let vp = by_id "ind-vp" in
  if List.mem "vp" wanted then Chart.set_volume_profile chart true;
  Jsx.listen vp "change" (fun _ -> Chart.set_volume_profile chart (Jsx.to_bool (Jsx.get vp "checked")));
  List.iter
    (fun (id, _, spec) ->
      let box = by_id ("ind-" ^ id) in
      if List.mem id wanted then toggle id spec true;
      Jsx.listen box "change" (fun _ -> toggle id spec (Jsx.to_bool (Jsx.get box "checked"))))
    indicator_choices

(* ---- Drawing toolbar ---- *)

let tool_names = Drawing.[ ("trend", Trend); ("ray", Ray); ("hline", Hline); ("vline", Vline); ("rect", Rect); ("fib", Fib) ]

let storage () = Jsx.get Jsx.window "localStorage"

(* Drawings persist in localStorage, per chart type. Storage can throw
   (private windows, blocked site data): then they just don't persist. *)
let setup_drawings chart ~key =
  let key () = Jsx.str ("tradecaml.drawings." ^ key ()) in
  let load () =
    Chart.set_drawings chart [];
    try
      let saved = Jsx.call (storage ()) "getItem" [| key () |] in
      if not (Jsx.is_nullish saved) then Chart.set_drawings chart (Drawing.of_string (Jsx.to_string saved))
    with _ -> ()
  in
  load ();
  let save () =
    try ignore (Jsx.call (storage ()) "setItem" [| key (); Jsx.str (Drawing.to_string (Chart.drawings chart)) |])
    with _ -> ()
  in
  Chart.set_on_drawings_change chart save;
  let mark k =
    let set id on = ignore (Jsx.call (Jsx.get (by_id id) "classList") "toggle" [| Jsx.str "on"; Jsx.bool on |]) in
    set "tool-cursor" (Option.is_none k);
    List.iter (fun (name, kind) -> set ("tool-" ^ name) (match k with Some x -> x = kind | None -> false)) tool_names
  in
  Chart.set_on_tool chart mark;
  mark None;
  let arm k =
    Chart.set_tool chart k;
    mark k
  in
  Jsx.listen (by_id "tool-cursor") "click" (fun _ -> arm None);
  List.iter (fun (name, kind) -> Jsx.listen (by_id ("tool-" ^ name)) "click" (fun _ -> arm (Some kind))) tool_names;
  Jsx.listen (by_id "tool-magnet") "click" (fun e ->
      Chart.set_magnet chart (not (Chart.magnet chart));
      ignore
        (Jsx.call (Jsx.get (Jsx.get e "currentTarget") "classList") "toggle"
           [| Jsx.str "on"; Jsx.bool (Chart.magnet chart) |]));
  Jsx.listen (by_id "tool-clear") "click" (fun _ ->
      Chart.set_drawings chart [];
      save ());
  load

(* ---- Scripted benchmark ---- *)

type phase = {
  label : string;
  setup : Chart.t -> unit;
  step : Chart.t -> int -> unit;  (* frame index within the phase *)
}

let phase_ms = 4000.

let pan c i =
  let amp = fst (Chart.plot_size_css c) *. 0.012 in
  Model.pan_px (Chart.model c) (amp *. sin (float_of_int i /. 20.) *. 2.);
  Chart.invalidate c

let zoom c i =
  let m = Chart.model c in
  Model.zoom_x_at m ~px:((Model.plot m).width *. 0.6)
    ~factor:(if i mod 240 < 120 then 0.965 else 1. /. 0.965);
  Chart.invalidate c

let sweep c i =
  let w, h = Chart.plot_size_css c in
  let f = float_of_int i /. 90. in
  Chart.set_pointer c ~x:(w *. (0.5 +. (0.45 *. sin f))) ~y:(h *. (0.5 +. (0.4 *. cos (f *. 1.3))))
    ~hover:true

let phases =
  [
    { label = "Pan, all points in view"; setup = Chart.fit; step = pan };
    { label = "Pan, 10% in view";
      setup = (fun c ->
          Chart.fit c;
          let m = Chart.model c in
          Model.zoom_x_at m ~px:((Model.plot m).width /. 2.) ~factor:0.1);
      step = pan };
    { label = "Zoom in/out"; setup = Chart.fit; step = zoom };
    { label = "Crosshair sweep"; setup = Chart.fit; step = sweep };
    { label = "Live: append every frame";
      setup = Chart.fit;
      step =
        (let r = Gen.rng 99l in
         fun c _ ->
           live_step c r ~new_point:true;
           live_step c r ~new_point:false) };
  ]

type result = {
  name : string;
  fps : float;
  work : Frame_stats.summary;
  interval : Frame_stats.summary;
  dropped : int;
  parts : (string * Frame_stats.summary) list;
}

let parts c =
  let s = Chart.stats c in
  [ ("geometry", Frame_stats.summary s.geom); ("series", Frame_stats.summary s.series);
    ("axes", Frame_stats.summary s.axes); ("overlay", Frame_stats.summary s.overlay) ]

let run_bench chart ~on_done =
  let results = ref [] in
  let rec start = function
    | [] -> on_done (List.rev !results)
    | p :: rest ->
        p.setup chart;
        Chart.set_pointer chart ~x:0. ~y:0. ~hover:false;
        let t0 = ref (-1.) and i = ref 0 and frames = ref 0 in
        Chart.add_driver chart (fun c ts ->
            if !t0 < 0. then begin
              (* Skip the first frame: it carries the phase switch. *)
              t0 := ts;
              Chart.reset_stats c;
              true
            end
            else if ts -. !t0 < phase_ms then begin
              incr frames;
              p.step c !i;
              incr i;
              Chart.request c;
              true
            end
            else begin
              let st = Chart.stats c in
              let iv = Frame_stats.summary st.interval in
              results :=
                { name = p.label; fps = float_of_int !frames *. 1000. /. (ts -. !t0);
                  work = Frame_stats.summary st.work; interval = iv;
                  dropped = Frame_stats.count_above st.interval (iv.p50 *. 1.5); parts = parts c }
                :: !results;
              Chart.set_pointer c ~x:0. ~y:0. ~hover:false;
              ignore (Jsx.call Jsx.window "setTimeout" [| Jsx.fn0 (fun () -> start rest); Jsx.int 250 |]);
              false
            end)
  in
  start phases

let json_summary (x : Frame_stats.summary) =
  "{\"n\":" ^ string_of_int x.n ^ ",\"mean\":" ^ ms3 x.mean ^ ",\"p50\":" ^ ms3 x.p50
  ^ ",\"p95\":" ^ ms3 x.p95 ^ ",\"p99\":" ^ ms3 x.p99 ^ ",\"max\":" ^ ms3 x.max ^ "}"

let results_json kind n rs =
  let phase r =
    "{\"name\":\"" ^ r.name ^ "\",\"fps\":" ^ Text.fixed 1 r.fps ^ ",\"work\":" ^ json_summary r.work
    ^ ",\"interval\":" ^ json_summary r.interval ^ ",\"dropped\":" ^ string_of_int r.dropped
    ^ ",\"parts\":{"
    ^ String.concat "," (List.map (fun (k, v) -> "\"" ^ k ^ "\":" ^ json_summary v) r.parts)
    ^ "}}"
  in
  "{\"library\":\"tradecaml\",\"renderer\":\"" ^ Chart.renderer_name kind ^ "\",\"points\":"
  ^ string_of_int n ^ ",\"phases\":[" ^ String.concat "," (List.map phase rs) ^ "]}"

let render_results el kind rs =
  let td s = "<td>" ^ s ^ "</td>" in
  let row r =
    "<tr>" ^ td r.name ^ td (Text.fixed 0 r.fps) ^ td (ms r.work.p50) ^ td (ms r.work.p95)
    ^ td (ms r.work.p99) ^ td (ms r.interval.p50) ^ td (ms r.interval.p95)
    ^ td (ms r.interval.p99) ^ td (string_of_int r.dropped) ^ "</tr>"
  in
  set_html el
    ("<div class=\"bt\">Benchmark · " ^ Chart.renderer_name kind
   ^ "</div><table><thead><tr><th>Phase</th><th>FPS</th><th colspan=3>Work p50/95/99 \
      ms</th><th colspan=3>Frame interval p50/95/99 ms</th><th>Slow</th></tr></thead><tbody>"
   ^ String.concat "" (List.map row rs) ^ "</tbody></table>")

(* Synchronous profiler: runs [frames] full frames back to back without
   requestAnimationFrame, so it works in hidden tabs and headless runs.
   Measures main-thread work only; GPU execution is not awaited. *)
let profile chart frames scenario =
  if scenario = "engine" then begin
    (* Autoscale + LOD only, no labels or drawing: compare with the Node bench. *)
    let m = Chart.model chart in
    Chart.fit chart;
    Chart.render_now chart;
    let st = Frame_stats.create frames in
    for i = 0 to frames - 1 do
      Model.pan_px m (8. *. sin (float_of_int i /. 20.));
      let a = Jsx.now () in
      Model.update m;
      Frame_stats.add st (Jsx.now () -. a)
    done;
    "engine x" ^ string_of_int frames ^ " width " ^ Text.fixed 0 (Model.plot m).width ^ "px  update "
    ^ p3 (Frame_stats.summary st)
    ^
    match Model.data m with
    | Model.Line _ -> "  verts " ^ string_of_int (Lod.length (Model.lod m))
    | Model.Bars _ -> "  candles " ^ string_of_int (Candles.drawn (Model.candles m))
  end
  else begin
  Chart.fit chart;
  Chart.reset_stats chart;
  for i = 0 to frames - 1 do
    (match scenario with
    | "crosshair" ->
        let w, h = Chart.plot_size_css chart in
        Chart.set_pointer chart ~x:(w *. (0.5 +. (0.45 *. sin (float_of_int i /. 30.)))) ~y:(h *. 0.5)
          ~hover:true
    | "zoom" -> zoom chart i
    | _ ->
        Model.pan_px (Chart.model chart) (8. *. sin (float_of_int i /. 20.));
        Chart.invalidate chart);
    Chart.render_now chart
  done;
  let s = Chart.stats chart in
  Chart.renderer_name (Chart.kind chart) ^ " " ^ scenario ^ " x" ^ string_of_int frames
  ^ "  work " ^ p3 (Frame_stats.summary s.work) ^ " | geometry+labels " ^ p3 (Frame_stats.summary s.geom)
  ^ " | series " ^ p3 (Frame_stats.summary s.series) ^ " | axes " ^ p3 (Frame_stats.summary s.axes)
  ^ " | overlay " ^ p3 (Frame_stats.summary s.overlay)
  end

(* ---- Page ---- *)

(* ---- A toy market maker, to show tracks ----

   Not a strategy: it quotes one lot either side of the last close, a
   third of the recent bar range wide, skewed against its inventory, and
   is filled whenever a completed bar trades through a quote. Fills go on
   the price as dots; inventory and marked P&L go in panes. Bars are
   processed once complete, so live fills lag by one bar. *)
let market_maker chart =
  let owner = ref (Bars.create ()) and next = ref 0 and org = ref 0 in
  let buys = ref (Track.create ~name:"Buys" ~overlay:true Track.Buys) in
  let sells = ref (Track.create ~name:"Sells" ~overlay:true Track.Sells) in
  let inv_t = ref (Track.create ~name:"Inventory" ~overlay:false Track.Step) in
  let pnl_t = ref (Track.create ~name:"P&L" ~overlay:false Track.Line) in
  let inv = ref 0. and cash = ref 0. and range = ref nan and rng = Gen.rng 99l in
  let reset b =
    List.iter (Chart.remove_track chart) [ !buys; !sells; !inv_t; !pnl_t ];
    buys := Track.create ~name:"Buys" ~overlay:true Track.Buys;
    sells := Track.create ~name:"Sells" ~overlay:true Track.Sells;
    inv_t := Track.create ~name:"Inventory" ~overlay:false Track.Step;
    pnl_t := Track.create ~name:"P&L" ~overlay:false Track.Line;
    List.iter (Chart.add_track chart) [ !buys; !sells; !inv_t; !pnl_t ];
    owner := b;
    org := Bars.origin b;
    (* Start near the right edge: a day of 1-minute bars is plenty. *)
    next := Int.max 1 (Bars.length b - 1440);
    inv := 0.;
    cash := 0.;
    range := nan
  in
  let step () =
    match Model.data (Chart.source chart) with
    | Model.Bars b when Bars.length b > 1 ->
        if b != !owner then reset b;
        (* History in front shifts indices: keep following the same bars. *)
        next := !next + (!org - Bars.origin b);
        org := Bars.origin b;
        let n = Bars.length b in
        let changed = !next < n - 1 in
        while !next < n - 1 do
          let i = !next in
          let t0 = Bars.time b i and dur = Bars.time b (i + 1) -. Bars.time b i in
          let mid = Bars.close b (i - 1) and lo = Bars.low b i and hi = Bars.high b i in
          let r = hi -. lo in
          range := if Float.is_nan !range then r else (0.95 *. !range) +. (0.05 *. r);
          let half = Float.max 1e-6 (!range /. 3.) in
          let skew = -.(!inv) *. half *. 0.15 in
          let bid = mid -. half +. skew and ask = mid +. half +. skew in
          let fill track ~price ~qty =
            let time = t0 +. (dur *. (0.05 +. (0.9 *. Gen.next rng))) in
            (time, fun () ->
                Track.add track ~time price;
                inv := !inv +. qty;
                cash := !cash -. (qty *. price);
                Track.add !inv_t ~time !inv)
          in
          let fills =
            (if lo <= bid && !inv < 10. then [ fill !buys ~price:bid ~qty:1. ] else [])
            @ if hi >= ask && !inv > -10. then [ fill !sells ~price:ask ~qty:(-1.) ] else []
          in
          List.iter (fun (_, f) -> f ()) (List.sort (fun (a, _) (b, _) -> Float.compare a b) fills);
          Track.add !pnl_t ~time:(t0 +. (dur *. 0.99)) (!cash +. (!inv *. Bars.close b i));
          incr next
        done;
        if changed then Chart.invalidate chart
    | _ -> ()
  in
  step ();
  ignore (Jsx.call Jsx.window "setInterval" [| Jsx.fn0 step; Jsx.int 250 |])

let () =
  candles_mode := param "type" <> Some "line";
  let n = match Option.bind (param "n") int_of_string_opt with Some n -> max 2 n | None -> 1_000_000 in
  let theme =
    theme_of (match param "theme" with Some t -> t | None -> if prefers_dark () then "dark" else "light")
  in
  apply_page_theme theme;
  let renderer = match param "renderer" with Some "canvas" -> Chart.Canvas2d | _ -> Chart.Webgpu in
  (* Candles come from the synthetic feed by symbol, or "SIM": n generated
     bars for benchmarks (also the line chart's data). *)
  let symbol =
    ref
      (match param "symbol" with
      | Some s -> s
      | None -> if param "bench" = Some "1" || not !candles_mode then "SIM" else "UREA")
  in
  let interval =
    ref (match Option.bind (param "interval") Interval.of_label with Some i -> i | None -> Interval.Minutes 1)
  in
  let feed =
    Feed.synthetic ~now:(Jsx.to_float (Jsx.call (Jsx.get Jsx.global "Date") "now" [||]) /. 1000.)
      ~defer:(fun k -> ignore (Jsx.call Jsx.window "setTimeout" [| Jsx.fn0 k; Jsx.int 120 |]))
      ~every:(fun sec f ->
        let id = Jsx.call Jsx.window "setInterval" [| Jsx.fn0 f; Jsx.int (int_of_float (sec *. 1000.)) |] in
        fun () -> ignore (Jsx.call Jsx.window "clearInterval" [| id |]))
      Feed.samples
  in
  let from_feed () = !candles_mode && not (String.equal !symbol "SIM") in
  let data, gen_ms = if from_feed () then (Model.Bars (Bars.create ()), 0.) else build_data n in
  let hud = by_id "hud" and results_el = by_id "results" in
  let sel_type = by_id "type" in
  Jsx.set sel_type "value" (Jsx.str (if !candles_mode then "candles" else "line"));
  Jsx.listen sel_type "change" (fun _ ->
      let loc = Jsx.get Jsx.window "location" in
      let p = Jsx.new_ (Jsx.get Jsx.global "URLSearchParams") [| Jsx.get loc "search" |] in
      ignore (Jsx.call p "set" [| Jsx.str "type"; Jsx.get sel_type "value" |]);
      Jsx.set loc "search" (Jsx.call p "toString" [||]));
  let sel_renderer = by_id "renderer" and sel_n = by_id "points" in
  let show_kind k =
    Jsx.set sel_renderer "value" (Jsx.str (match k with Chart.Webgpu -> "webgpu" | _ -> "canvas"))
  in
  show_kind renderer;
  Jsx.set sel_n "value" (Jsx.str (string_of_int n));
  let parent = by_id "chart" and name = "SIM · 1m" in
  let chart =
    match data with
    | Model.Bars b -> Chart.create_candles ~theme ~renderer ~name ~on_ready:show_kind ~parent b
    | Model.Line s -> Chart.create ~theme ~renderer ~name ~on_ready:show_kind ~parent s
  in
  if from_feed () then Chart.connect chart feed ~symbol:!symbol ~interval:!interval;
  let reload_drawings =
    setup_drawings chart ~key:(fun () -> if !candles_mode then !symbol else "line")
  in
  (* Symbol, interval and status *)
  let sel_symbol = by_id "symbol" and status = by_id "status" in
  set_html sel_symbol
    (String.concat ""
       (List.map
          (fun (s : Feed.symbol) -> "<option value=\"" ^ s.name ^ "\">" ^ s.name ^ " · " ^ s.description ^ "</option>")
          feed.symbols)
    ^ "<option value=\"SIM\">SIM · generated benchmark data</option>");
  Jsx.set sel_symbol "value" (Jsx.str !symbol);
  set_html (by_id "intervals")
    (String.concat ""
       (List.map (fun i -> "<button id=\"iv-" ^ Interval.label i ^ "\">" ^ Interval.label i ^ "</button>") Interval.all));
  let show id on = Jsx.style (by_id id) "display" (if on then "" else "none") in
  let controls () =
    show "symbol" !candles_mode;
    show "intervals" (from_feed ());
    show "points" (not (from_feed ()));
    show "live" (not (from_feed ()));
    List.iter
      (fun i ->
        ignore
          (Jsx.call (Jsx.get (by_id ("iv-" ^ Interval.label i)) "classList") "toggle"
             [| Jsx.str "on"; Jsx.bool (Interval.equal i !interval) |]))
      Interval.all
  in
  controls ();
  (* Only the demo invents orders and trades. Keep the tape handed to
     the chart: its live prints go on the end, older pages in front. *)
  let market = ref None and scratch = Depth.create () in
  let load_market () =
    match Model.data (Chart.source chart), Chart.chart_style chart with
    | Model.Bars b, (Footprint | Heatmap) when Bars.length b > 0 ->
        let tape, book = match !market with
          | Some (owner, tape, book) when owner == b -> tape, book
          | _ ->
              let tape = Gen.synthetic_trades ~from:(Int.max 0 (Bars.length b - 2000)) b in
              Chart.set_trades chart tape;
              tape, None
        in
        let book = match Chart.chart_style chart, book with
          | Heatmap, None ->
              let bk = Gen.synthetic_book b in
              Chart.set_book chart bk;
              Some bk
          | _ -> book
        in
        market := Some (b, tape, book)
    | _ -> ()
  in
  let update_depth () =
    match !market with
    | Some (b, _, Some bk) -> Gen.synthetic_depth bk scratch (Bars.length b - 1)
    | _ -> ()
  in
  let replace data = market := None; set_data chart data; load_market () in
  (* Bar style *)
  let sel_style = by_id "style" in
  set_html sel_style
    (String.concat ""
       (List.map (fun st -> "<option value=\"" ^ Style.name st ^ "\">" ^ Style.label st ^ "</option>") Style.all));
  if !candles_mode then begin
    (match Option.bind (param "style") Style.of_name with
    | Some st -> Chart.set_chart_style chart st
    | None -> ());
    load_market ();
    Jsx.set sel_style "value" (Jsx.str (Style.name (Chart.chart_style chart)));
    Jsx.listen sel_style "change" (fun _ ->
        Option.iter (Chart.set_chart_style chart) (Style.of_name (Jsx.to_string (Jsx.get sel_style "value")));
        load_market ())
  end
  else Jsx.style sel_style "display" "none";
  Chart.set_on_feed_event chart (fun ev ->
      match ev with
      | Feed.Loading -> set_text status ("Loading " ^ !symbol ^ " · " ^ Interval.label !interval ^ "…")
      | Feed.Loaded -> market := None; load_market (); set_text status ""
      | Feed.Prepended k ->
          Option.iter (fun (b, tape, book) ->
              Trades.prepend tape (Gen.synthetic_trades ~until:k b);
              Option.iter (fun bk ->
                  for i = Book.first bk to k - 1 do Gen.synthetic_depth bk scratch i done) book) !market;
          set_text status ("+" ^ count k ^ " older bars");
          ignore
            (Jsx.call Jsx.window "setTimeout" [| Jsx.fn0 (fun () -> set_text status ""); Jsx.int 1500 |])
      | Feed.Live -> update_depth ());
  Jsx.listen sel_symbol "change" (fun _ ->
      symbol := Jsx.to_string (Jsx.get sel_symbol "value");
      if from_feed () then
        (match Chart.session chart with
        | Some _ -> Chart.set_symbol chart !symbol
        | None -> Chart.connect chart feed ~symbol:!symbol ~interval:!interval)
      else begin
        let d, _ = build_data (int_of_string (Jsx.to_string (Jsx.get (by_id "points") "value"))) in
        replace d;
        Chart.set_name chart "SIM · 1m"
      end;
      reload_drawings ();
      controls ());
  List.iter
    (fun i ->
      Jsx.listen (by_id ("iv-" ^ Interval.label i)) "click" (fun _ ->
          interval := i;
          if from_feed () then Chart.set_interval chart i;
          controls ()))
    Interval.all;
  if !candles_mode then setup_indicators chart
  else Jsx.style (by_id "ind-menu") "display" "none";
  if !candles_mode && param "mm" = Some "1" then market_maker chart;
  (* Toolbar *)
  Jsx.listen (by_id "theme") "click" (fun _ ->
      let th = if (Chart.theme chart).name = "dark" then Theme.light else Theme.dark in
      apply_page_theme th;
      Chart.set_theme chart th);
  Jsx.listen sel_renderer "change" (fun _ ->
      let k =
        if Jsx.to_string (Jsx.get sel_renderer "value") = "canvas" then Chart.Canvas2d else Chart.Webgpu
      in
      Chart.set_renderer ~on_ready:show_kind chart k);
  Jsx.listen sel_n "change" (fun _ ->
      let d, _ = build_data (int_of_string (Jsx.to_string (Jsx.get sel_n "value"))) in
      replace d);
  let live = ref false and live_timer = ref (Jsx.int 0) in
  let rng = Gen.rng 1234l and sub = ref 0 in
  Jsx.listen (by_id "live") "click" (fun e ->
      live := not !live;
      ignore
        (Jsx.call (Jsx.get (Jsx.get e "currentTarget") "classList") "toggle"
           [| Jsx.str "on"; Jsx.bool !live |]);
      if !live then
        live_timer :=
          Jsx.call Jsx.window "setInterval"
            [| Jsx.fn0 (fun () ->
                   incr sub;
                   live_step chart rng ~new_point:(!sub mod 12 = 0);
                   update_depth ());
               Jsx.int 50 |]
      else ignore (Jsx.call Jsx.window "clearInterval" [| !live_timer |]));
  Jsx.listen (by_id "fit") "click" (fun _ -> Chart.fit chart);
  let run () =
    set_text (by_id "bench") "Running…";
    set_html results_el "";
    run_bench chart ~on_done:(fun rs ->
        set_text (by_id "bench") "Benchmark";
        let kind = Chart.kind chart in
        render_results results_el kind rs;
        let json = results_json kind (Model.length (Chart.model chart)) rs in
        Jsx.set Jsx.window "tradecamlBench" (Jsx.call (Jsx.get Jsx.global "JSON") "parse" [| Jsx.str json |]);
        Jsx.log (Jsx.str json))
  in
  Jsx.listen (by_id "bench") "click" (fun _ -> run ());
  Jsx.set Jsx.window "tradecamlProfile"
    (Jsx.fn2 (fun frames scenario ->
         Jsx.str (profile chart (Jsx.to_int frames) (Jsx.to_string scenario))));
  (* HUD, refreshed off the frame path *)
  let refresh () =
    let m = Chart.model chart and st = Chart.stats chart in
    let mem =
      let pm = Jsx.get (Jsx.get Jsx.global "performance") "memory" in
      if Jsx.is_nullish pm then "n/a" else Text.fixed 0 (Jsx.fl pm "usedJSHeapSize" /. 1048576.) ^ " MB"
    in
    let w = Frame_stats.summary st.work and iv = Frame_stats.summary st.interval in
    let shape =
      match Model.data m with
      | Model.Line _ ->
          let lod = Model.lod m in
          " pts · " ^ count (Lod.visible lod) ^ " visible · " ^ string_of_int (Lod.length lod)
          ^ " verts" ^ if Lod.reduced lod then " (M4)" else ""
      | Model.Bars _ ->
          let o = Model.candles m in
          " bars · " ^ count (Candles.visible o) ^ " visible · " ^ string_of_int (Candles.drawn o)
          ^ " candles" ^ if Candles.group o > 1 then " (×" ^ string_of_int (Candles.group o) ^ ")" else ""
    in
    set_text hud
      (Chart.renderer_name (Chart.kind chart) ^ " · " ^ count (Model.length m) ^ shape
     ^ "\nwork   p50 " ^ ms w.p50 ^ "  p95 " ^ ms w.p95 ^ "  p99 " ^ ms w.p99 ^ " ms  (geometry "
     ^ ms (Frame_stats.summary st.geom).p50 ^ ")\nframe  p50 " ^ ms iv.p50 ^ "  p95 " ^ ms iv.p95 ^ "  p99 "
     ^ ms iv.p99 ^ " ms  · heap " ^ mem ^ "\nload   " ^ Text.fixed 0 gen_ms ^ " ms")
  in
  ignore (Jsx.call Jsx.window "setInterval" [| Jsx.fn0 refresh; Jsx.int 250 |]);
  Jsx.listen Jsx.window "keydown" (fun e ->
      if Jsx.to_string (Jsx.get e "key") = "h" then
        ignore (Jsx.call (Jsx.get hud "classList") "toggle" [| Jsx.str "hidden" |]));
  if param "bench" = Some "1" then ignore (Jsx.call Jsx.window "setTimeout" [| Jsx.fn0 run; Jsx.int 800 |])
