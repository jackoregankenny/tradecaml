(* One chart and as many candles as you like. The page says how much work each
   frame takes, and can time itself. The address can choose what it shows:
   docs/building.md lists the settings. *)

open Tradecaml
open Tradecaml_web
open Demo_page

let set_html e s = Jsx.set e "innerHTML" (Jsx.str s)
let value e = Jsx.to_string (Jsx.get e "value")
let set_value e s = Jsx.set e "value" (Jsx.str s)
let mark id on =
  ignore (Jsx.call (element id) "setAttribute" [| Jsx.str "aria-pressed"; Jsx.str (string_of_bool on) |])

(* {1 The market} *)

(* ?type=line draws a line instead, to compare with charts that only do lines. *)
let lines = Option.equal String.equal (param "type") (Some "line")

let market n =
  if lines then
    let xs, ys = Gen.walk n in
    Model.Line (Series.of_arrays xs ys)
  else Model.Bars (Gen.bars n)

(* One live update: a trade in the newest candle, or a new one. *)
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
let count n = Text.group (string_of_int n)
let p3 (s : Frame_stats.summary) = ms s.p50 ^ "/" ^ ms s.p95 ^ "/" ^ ms s.p99

(* {1 Indicators} *)

let indicators =
  Indicator.
    [ "sma20", "Average of 20 (SMA)", Sma 20; "ema50", "Average of 50 (EMA)", Ema 50;
      "bb20", "Bollinger bands", Bollinger (20, 2.); "vwap", "Average price paid (VWAP)", Vwap;
      "rsi14", "RSI", Rsi 14; "macd", "MACD", Macd (12, 26, 9) ]

let setup_indicators chart =
  let wanted = String.split_on_char ',' (Option.value (param "ind") ~default:"sma20,ema50") in
  let wants id = List.mem id wanted in
  let row (id, label) =
    "<label><input type=\"checkbox\" id=\"ind-" ^ id ^ "\"" ^ (if wants id then " checked" else "") ^ "> "
    ^ label ^ "</label>"
  in
  set_html (element "indicators")
    (String.concat "" (List.map (fun (id, label, _) -> row (id, label)) indicators)
    ^ row ("vp", "Volume at each price"));
  let on_change id set =
    let box = element ("ind-" ^ id) in
    if wants id then set true;
    Jsx.listen box "change" (fun _ -> set (Jsx.to_bool (Jsx.get box "checked")))
  in
  List.iter
    (fun (id, _, spec) ->
      let shown = ref None in
      on_change id (fun on ->
          Option.iter (Chart.remove_indicator chart) !shown;
          shown := if on then Some (Chart.add_indicator chart spec) else None))
    indicators;
  on_change "vp" (Chart.set_volume_profile chart)

(* {1 Drawing on the chart} *)

let setup_drawing chart =
  let tools = Drawing.[ "trend", Trend; "ray", Ray; "hline", Hline; "vline", Vline; "rect", Rect; "fib", Fib ] in
  let show tool =
    mark "tool-cursor" (Option.is_none tool);
    List.iter (fun (id, kind) -> mark ("tool-" ^ id) (Option.equal ( = ) tool (Some kind))) tools
  in
  let pick tool = Chart.set_tool chart tool; show tool in
  Chart.set_on_tool chart show;
  show None;
  click "tool-cursor" (fun () -> pick None);
  List.iter (fun (id, kind) -> click ("tool-" ^ id) (fun () -> pick (Some kind))) tools;
  click "tool-magnet" (fun () ->
      Chart.set_magnet chart (not (Chart.magnet chart));
      mark "tool-magnet" (Chart.magnet chart));
  click "tool-clear" (fun () -> Chart.set_drawings chart [])

(* {1 The speed test} *)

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
    { label = "Drag, everything in view"; setup = Chart.fit; step = pan };
    { label = "Drag, a tenth in view";
      setup = (fun c ->
          Chart.fit c;
          let m = Chart.model c in
          Model.zoom_x_at m ~px:((Model.plot m).width /. 2.) ~factor:0.1);
      step = pan };
    { label = "Zoom in and out"; setup = Chart.fit; step = zoom };
    { label = "Move the pointer"; setup = Chart.fit; step = sweep };
    { label = "Add one every frame";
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

let render_results el rs =
  let td s = "<td>" ^ s ^ "</td>" in
  let row r =
    "<tr>" ^ td r.name ^ td (Text.fixed 0 r.fps) ^ td (ms r.work.p50) ^ td (ms r.work.p95)
    ^ td (ms r.work.p99) ^ td (string_of_int r.dropped) ^ "</tr>"
  in
  set_html el
    ("<table><thead><tr><th>Test</th><th>Frames a second</th><th>Usual work, ms</th>\
      <th>1 in 20 take over</th><th>1 in 100 take over</th><th>Late frames</th></tr></thead><tbody>"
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

(* {1 The page} *)

(* Zoom until [until] candles are in view, over a second or so. *)
let fly chart ~until finish =
  let m = Chart.model chart in
  let first, last = Model.visible m in
  let from = float (last - first) and start = ref nan in
  let ratio = float until /. from in
  if lines || prefers "(prefers-reduced-motion: reduce)" then finish chart
  else
    Chart.add_driver chart (fun _ now ->
        if Float.is_nan !start then start := now;
        let t = (now -. !start) /. 1200. in
        if t >= 1. then (finish chart; false)
        else begin
          let eased = t *. t *. (3. -. (2. *. t)) in
          Model.show_last m (int_of_float (from *. (ratio ** eased)));
          Chart.invalidate chart;
          true
        end)

(* Footprints need trades and the heatmap needs waiting orders. Make them up
   when one of those styles is first chosen, for the newest candles only. *)
let setup_style chart =
  let made = ref None and scratch = Depth.create () in
  let prepare () =
    match Model.data (Chart.source chart), Chart.chart_style chart with
    | Model.Bars b, style ->
        (* Let go of the last market's candles. *)
        (match !made with Some (owner, _) when owner != b -> made := None | _ -> ());
        if style = Footprint || style = Heatmap then begin
          let book = match !made with
            | Some (_, book) -> book
            | None ->
                Chart.set_trades chart
                  (Gen.synthetic_trades ~from:(Int.max 0 (Bars.length b - 2000)) b);
                None
          in
          let book = match style, book with
            | Heatmap, None ->
                let book = Gen.synthetic_book b in
                Chart.set_book chart book;
                Some book
            | _ -> book
          in
          made := Some (b, book)
        end
    | _ -> ()
  in
  let select = element "style" in
  set_html select
    (String.concat ""
       (List.map
          (fun s -> "<option value=\"" ^ Style.name s ^ "\">" ^ Style.label s ^ "</option>")
          Style.all));
  let choose name =
    Option.iter (Chart.set_chart_style chart) (Style.of_name name);
    prepare ();
    (* These two only make sense up close. *)
    (match Chart.chart_style chart with
    | Footprint -> Model.show_last (Chart.model chart) 14
    | Heatmap -> Model.show_last (Chart.model chart) 110
    | _ -> ());
    Chart.invalidate chart
  in
  Option.iter choose (param "style");
  set_value select (Style.name (Chart.chart_style chart));
  Jsx.listen select "change" (fun _ -> choose (value select));
  let ticked () = match !made with
    | Some (b, Some book) -> Gen.synthetic_depth book scratch (Bars.length b - 1)
    | _ -> ()
  in
  prepare, ticked

let () =
  let start = match Option.bind (param "n") int_of_string_opt with Some n -> max 2 n | None -> 1_000_000 in
  let renderer = match param "renderer" with Some "canvas" -> Chart.Canvas2d | _ -> Chart.Webgpu in
  let sel_renderer = element "renderer" and sel_n = element "count" in
  let show_renderer k = set_value sel_renderer (match k with Chart.Webgpu -> "webgpu" | _ -> "canvas") in
  set_value sel_n (string_of_int start);
  let parent = element "chart" and name = "Made-up market" and on_ready = show_renderer in
  let chart = match market start with
    | Model.Bars b -> Chart.create_candles ~theme ~renderer ~name ~on_ready ~parent b
    | Model.Line s -> Chart.create ~theme ~renderer ~name ~on_ready ~parent s
  in
  show_renderer (Chart.kind chart);
  let prepare_style, style_ticked =
    if lines then (fun () -> ()), (fun () -> ())
    else begin
      setup_indicators chart;
      setup_style chart
    end
  in
  if lines then List.iter (fun id -> Jsx.style (element id) "display" "none") [ "style"; "indicators-menu" ];
  setup_drawing chart;
  (* Ten million take a few seconds to make up. Say so, and give the page a
     moment to show it. *)
  let making = ref false in
  let after ms f = ignore (Jsx.call Jsx.window "setTimeout" [| Jsx.fn0 f; Jsx.int ms |]) in
  Jsx.listen sel_n "change" (fun _ ->
      let n = int_of_string (value sel_n) in
      making := true;
      text "rows" ("Making up " ^ count n ^ (if lines then " points…" else " candles…"));
      after 50 (fun () ->
          (match market n with
          | Model.Bars b -> Chart.set_bars chart b
          | Model.Line s -> Chart.set_series chart s);
          prepare_style ();
          Chart.reset_stats chart;
          making := false));
  Jsx.listen sel_renderer "change" (fun _ ->
      Chart.set_renderer ~on_ready chart
        (if String.equal (value sel_renderer) "canvas" then Chart.Canvas2d else Chart.Webgpu));
  click "all" (fun () -> fly chart ~until:(Model.length (Chart.model chart)) Chart.fit);
  click "latest" (fun () -> fly chart ~until:150 Chart.reset);
  (* Twenty trades a second, and a new candle every twelve. *)
  let live = ref None and rng = Gen.rng 1234l and trades = ref 0 in
  let toggle_live () =
    (match !live with
    | Some timer ->
        ignore (Jsx.call Jsx.window "clearInterval" [| timer |]);
        live := None
    | None ->
        let trade () =
          incr trades;
          live_step chart rng ~new_point:(!trades mod 12 = 0);
          style_ticked ()
        in
        live := Some (Jsx.call Jsx.window "setInterval" [| Jsx.fn0 trade; Jsx.int 50 |]));
    text "live" (if Option.is_none !live then "Go live" else "Stop")
  in
  click "live" toggle_live;
  let run () =
    let points = Model.length (Chart.source chart) in
    let busy on =
      List.iter (fun id -> Jsx.set (element id) "disabled" (Jsx.bool on))
        [ "bench"; "count"; "renderer"; "style"; "live"; "all"; "latest" ]
    in
    if Option.is_some !live then toggle_live ();
    busy true;
    text "bench" "Running…";
    run_bench chart ~on_done:(fun rs ->
        busy false;
        text "bench" "Run it again";
        render_results (element "results") rs;
        let json = results_json (Chart.kind chart) points rs in
        Jsx.set Jsx.window "tradecamlBench" (Jsx.call (Jsx.get Jsx.global "JSON") "parse" [| Jsx.str json |]);
        Jsx.log (Jsx.str json))
  in
  click "bench" run;
  if Option.equal String.equal (param "bench") (Some "1") then
    after 800 run;
  Jsx.set Jsx.window "tradecamlProfile"
    (Jsx.fn2 (fun frames scenario -> Jsx.str (profile chart (Jsx.to_int frames) (Jsx.to_string scenario))));
  (* What the chart is doing, four times a second rather than on every frame. *)
  let describe () =
    let m = Chart.model chart in
    let visible, drawn, kind, shape = match Model.data m with
      | Model.Line _ -> let l = Model.lod m in Lod.visible l, Lod.length l, " points", " corners"
      | Model.Bars _ -> let c = Model.candles m in Candles.visible c, Candles.drawn c, " candles", ""
    in
    let work = (Frame_stats.summary (Chart.stats chart).work).p50 in
    if not !making then text "rows"
      (count (Model.length m) ^ kind ^ " · " ^ count visible ^ " in view, drawn as " ^ count drawn ^ shape
      ^ if Float.is_nan work then "" else " · " ^ ms work ^ " ms a frame")
  in
  describe ();
  ignore (Jsx.call Jsx.window "setInterval" [| Jsx.fn0 describe; Jsx.int 250 |])
