(* JavaScript entry point:

     const chart = tradecaml.lineChart(element, {
       x: Float64Array | number[],  // seconds since epoch, non-decreasing
       y: Float64Array | number[],
       theme: "dark" | "light", renderer: "webgpu" | "canvas", name: "BTC" });
     chart.append(x, y); chart.setLast(y); chart.setData(x, y);
     chart.fit(); chart.setTheme("light"); chart.destroy();

     const candles = tradecaml.candleChart(element, {
       time, open, high, low, close, volume,  // equal-length arrays, time increasing
       theme, renderer, name, visibleBars: 150 });
     candles.appendBar(time, open, high, low, close, volume);
     candles.tick(price, volume);  // a trade in the forming bar
     candles.setData({time, open, high, low, close, volume});
     candles.fit(); candles.reset(); candles.setTheme("light"); candles.destroy();
     const id = candles.addIndicator("rsi", { period: 14 });  // sma ema bb rsi macd vwap
     candles.removeIndicator(id);
     chart.setScale("log");  // "linear" | "log" | "percent" | "indexed", both kinds
     chart.setTool("trend");  // ray hline vline rect fib, or null; then click on the chart
     chart.setMagnet(true);
     const saved = chart.getDrawings(); chart.setDrawings(saved);
     chart.onDrawingsChange(() => localStorage.drawings = chart.getDrawings());

     // Data feeds: bars by symbol and interval, history paged in on scroll.
     const feed = tradecaml.syntheticFeed();  // or your own:
     //   { history(symbol, interval, before, count, done)  -> done({time, open, ...}),
     //     subscribe(symbol, interval, onTrade(time, price, volume)) -> unsubscribe }
     const live = tradecaml.candleChart(el, { datafeed: feed, symbol: "UREA", interval: "5m" });
     live.setSymbol("DAP"); live.setInterval("1H"); live.onFeedEvent(name => ...);
     live.setStyle("heikin-ashi");  // candles hollow bars heikin-ashi line area baseline
     live.setVolumeProfile(true);   // visible-range volume profile

     // A drop-in for TradingView's Charting Library widget, on a datafeed
     // written for it (see docs/api.md):
     const widget = new tradecaml.widget({ container, datafeed, symbol: "ACME", interval: "5" });
     widget.onChartReady(() => widget.activeChart().createStudy("MACD")); *)

open Tradecaml
open Tradecaml_web

external geti : Jsx.t -> int -> float = "caml_js_get"

let opt o k = let v = Jsx.get o k in if Jsx.is_nullish v then None else Some v
let opt_string o k = Option.map Jsx.to_string (opt o k)
let theme_of = function Some "light" -> Theme.light | _ -> Theme.dark

let series_of x y =
  let n = Jsx.to_int (Jsx.get x "length") in
  if Jsx.to_int (Jsx.get y "length") <> n then invalid_arg "tradecaml: x and y differ in length";
  let s = Series.create () in
  for i = 0 to n - 1 do
    Series.append s (geti x i) (geti y i)
  done;
  s

let column o k n =
  let a = match opt o k with Some v -> v | None -> Jsx.arr [||] in
  if Jsx.to_int (Jsx.get a "length") <> n then invalid_arg ("tradecaml: " ^ k ^ " length differs");
  a

let bars_of o =
  let time = match opt o "time" with Some v -> v | None -> Jsx.arr [||] in
  let n = Jsx.to_int (Jsx.get time "length") in
  let op = column o "open" n and hi = column o "high" n and lo = column o "low" n in
  let cl = column o "close" n and vo = column o "volume" n in
  let b = Bars.create () in
  for i = 0 to n - 1 do
    Bars.append b ~time:(geti time i) ~open_:(geti op i) ~high:(geti hi i) ~low:(geti lo i)
      ~close:(geti cl i) ~volume:(geti vo i)
  done;
  b

let scale_of s =
  match Jsx.to_string s with
  | "log" -> Model.Log
  | "percent" -> Model.Percent
  | "indexed" -> Model.Indexed
  | _ -> Model.Linear

(* Methods every chart object has. *)
let common chart =
  let m1 f = Jsx.wrap1 f in
  [| ("setScale", m1 (fun s -> Chart.set_scale chart (scale_of s)));
     ("setTool",
      m1 (fun k -> Chart.set_tool chart (if Jsx.is_nullish k then None else Drawing.of_name (Jsx.to_string k))));
     ("setMagnet", m1 (fun b -> Chart.set_magnet chart (Jsx.to_bool b)));
     ("getDrawings", Jsx.fn2 (fun _ _ -> Jsx.str (Drawing.to_string (Chart.drawings chart))));
     ("setDrawings", m1 (fun s -> Chart.set_drawings chart (Drawing.of_string (Jsx.to_string s))));
     ("onDrawingsChange",
      m1 (fun f -> Chart.set_on_drawings_change chart (fun () -> ignore (Jsx.call f "call" [| Jsx.null |]))));
     (* Bar indices on candle charts (bar i at i), x values on line charts. *)
     ("visibleRange",
      Jsx.fn2 (fun _ _ -> let v = Model.view (Chart.model chart) in Jsx.arr [| Jsx.num v.x0; Jsx.num v.x1 |]));
     ("setVisibleRange",
      Jsx.fn2 (fun a b ->
          let v = Model.view (Chart.model chart) in
          v.x0 <- Jsx.to_float a;
          v.x1 <- Jsx.to_float b;
          Chart.invalidate chart;
          Jsx.null));
     (* The crosshair at CSS px in the plot, as if the pointer were there. *)
     ("setCrosshair",
      Jsx.fn2 (fun x y -> Chart.set_pointer chart ~x:(Jsx.to_float x) ~y:(Jsx.to_float y) ~hover:true; Jsx.null));
     ("clearCrosshair", Jsx.fn0 (fun () -> Chart.set_pointer chart ~x:0. ~y:0. ~hover:false)) |]

let renderer_of opts =
  match opt_string opts "renderer" with Some "canvas" -> Chart.Canvas2d | _ -> Chart.Webgpu

(* "sma" {period}, "ema" {period}, "bb" {period, mult}, "rsi" {period},
   "macd" {fast, slow, signal}, "vwap". *)
let spec_of name params =
  let p = if Jsx.is_nullish params then Jsx.obj [||] else params in
  let int k d = match opt p k with Some v -> Jsx.to_int v | None -> d in
  let fl k d = match opt p k with Some v -> Jsx.to_float v | None -> d in
  match Jsx.to_string name with
  | "sma" -> Indicator.Sma (int "period" 20)
  | "ema" -> Indicator.Ema (int "period" 20)
  | "bb" -> Indicator.Bollinger (int "period" 20, fl "mult" 2.)
  | "rsi" -> Indicator.Rsi (int "period" 14)
  | "macd" -> Indicator.Macd (int "fast" 12, int "slow" 26, int "signal" 9)
  | "vwap" -> Indicator.Vwap
  | other -> invalid_arg ("tradecaml: unknown indicator " ^ other)

(* ---- Data feeds ---- *)

let set_timeout f ms = ignore (Jsx.call Jsx.window "setTimeout" [| Jsx.fn0 f; Jsx.int ms |])

let every sec f =
  let id = Jsx.call Jsx.window "setInterval" [| Jsx.fn0 f; Jsx.int (int_of_float (sec *. 1000.)) |] in
  fun () -> ignore (Jsx.call Jsx.window "clearInterval" [| id |])

let interval_of v =
  match if Jsx.is_nullish v then None else Interval.of_label (Jsx.to_string v) with
  | Some i -> i
  | None -> Interval.Minutes 1

let bars_to_js b =
  let n = Bars.length b in
  let col f = Jsx.arr (Array.init n (fun i -> Jsx.num (f b i))) in
  Jsx.obj
    [| ("time", col Bars.time); ("open", col Bars.open_); ("high", col Bars.high);
       ("low", col Bars.low); ("close", col Bars.close); ("volume", col Bars.volume) |]

(* A JS datafeed: { history(symbol, interval, before, count, done(bars)),
   subscribe(symbol, interval, onTrade(time, price, volume)) -> unsubscribe }.
   [before] is Infinity for the latest bars; intervals are "1m" .. "W". *)
let feed_of_js o =
  { Feed.symbols = [];
    history =
      (fun ~symbol ~interval ~before ~count k ->
        ignore
          (Jsx.call o "history"
             [| Jsx.str symbol; Jsx.str (Interval.label interval); Jsx.num before; Jsx.int count;
                Jsx.wrap1 (fun bars -> k (bars_of bars)) |]));
    subscribe =
      (fun ~symbol ~interval live ->
        let unsub =
          Jsx.call o "subscribe"
            [| Jsx.str symbol; Jsx.str (Interval.label interval);
               Jsx.fn6 (fun t p v _ _ _ ->
                   live.trade ~time:(Jsx.to_float t) ~price:(Jsx.to_float p) ~volume:(Jsx.to_float v);
                   Jsx.null) |]
        in
        fun () -> if not (Jsx.is_nullish unsub) then ignore (Jsx.fun_call unsub [||])) }

(* The synthetic feed, in the JS datafeed shape (answers after 120 ms). *)
let synthetic_feed () =
  let feed =
    Feed.synthetic ~now:(Jsx.to_float (Jsx.call (Jsx.get Jsx.global "Date") "now" [||]) /. 1000.)
      ~defer:(fun k -> set_timeout k 120) ~every Feed.samples
  in
  Jsx.obj
    [| ("symbols",
        Jsx.arr
          (Array.of_list
             (List.map
                (fun (s : Feed.symbol) ->
                  Jsx.obj [| ("name", Jsx.str s.name); ("description", Jsx.str s.description) |])
                feed.symbols)));
       ("history",
        Jsx.fn6 (fun symbol interval before count k _ ->
            feed.history ~symbol:(Jsx.to_string symbol) ~interval:(interval_of interval)
              ~before:(Jsx.to_float before) ~count:(Jsx.to_int count) (fun b ->
                ignore (Jsx.fun_call k [| bars_to_js b |]));
            Jsx.null));
       ("subscribe",
        Jsx.fn6 (fun symbol interval f _ _ _ ->
            let stop =
              feed.subscribe ~symbol:(Jsx.to_string symbol) ~interval:(interval_of interval)
                { trade = (fun ~time ~price ~volume -> ignore (Jsx.fun_call f [| Jsx.num time; Jsx.num price; Jsx.num volume |]));
                  bar = (fun ~time:_ ~open_:_ ~high:_ ~low:_ ~close:_ ~volume:_ -> ()) }
            in
            Jsx.fn0 stop)) |]

let event_name = function
  | Feed.Loading -> "loading" | Feed.Loaded -> "loaded" | Feed.Prepended _ -> "prepended"
  | Feed.Live -> "live"

(* The candle chart object's methods. *)
let candle_methods chart =
  let m0 f = Jsx.fn0 f and m1 f = Jsx.wrap1 f and m2 f = Jsx.fn2 f in
  let f = Jsx.to_float in
  (* An association list: Hashtbl would link Random and with it Printf. *)
  let ids = ref [] and next = ref 0 in
  [| ("addIndicator",
        m2 (fun name params ->
            let ind = Chart.add_indicator chart (spec_of name params) in
            incr next;
            ids := (!next, ind) :: !ids;
            Jsx.int !next));
       ("setStyle",
        m1 (fun s ->
            Option.iter (Chart.set_chart_style chart) (Style.of_name (Jsx.to_string s))));
       ("setVolumeProfile", m1 (fun on -> Chart.set_volume_profile chart (Jsx.to_bool on)));
       ("setSymbol", m1 (fun s -> Chart.set_symbol chart (Jsx.to_string s)));
       ("setInterval", m1 (fun i -> Chart.set_interval chart (interval_of i)));
       ("onFeedEvent",
        m1 (fun f ->
            Chart.set_on_feed_event chart (fun ev ->
                ignore (Jsx.fun_call f [| Jsx.str (event_name ev) |]))));
       ("removeIndicator",
        m1 (fun id ->
            let id = Jsx.to_int id in
            Option.iter
              (fun (_, ind) -> Chart.remove_indicator chart ind)
              (List.find_opt (fun (k, _) -> Int.equal k id) !ids);
            ids := List.filter (fun (k, _) -> not (Int.equal k id)) !ids));
       ("appendBar",
        Jsx.fn6 (fun t o h l c v ->
            Chart.append_bar chart ~time:(f t) ~open_:(f o) ~high:(f h) ~low:(f l) ~close:(f c)
              ~volume:(f v);
            Jsx.null));
       ("tick", m2 (fun p v -> Chart.tick chart ~price:(f p) ~volume:(f v); Jsx.null));
       ("setData", m1 (fun o -> Chart.set_bars chart (bars_of o)));
       ("fit", m0 (fun () -> Chart.fit chart));
       ("reset", m0 (fun () -> Chart.reset chart));
       ("setTheme", m1 (fun t -> Chart.set_theme chart (theme_of (Some (Jsx.to_string t)))));
       ("destroy", m0 (fun () -> Chart.destroy chart)) |]
    |> fun own -> Jsx.obj (Array.append own (common chart))

let candle_chart parent opts =
  let visible_bars = Option.map Jsx.to_int (opt opts "visibleBars") in
  let chart =
    Chart.create_candles ~theme:(theme_of (opt_string opts "theme")) ~renderer:(renderer_of opts)
      ?name:(opt_string opts "name") ?visible_bars ~parent
      (if Option.is_some (opt opts "datafeed") then Bars.create () else bars_of opts)
  in
  Option.iter
    (fun df ->
      Chart.connect chart (feed_of_js df)
        ~symbol:(match opt_string opts "symbol" with Some s -> s | None -> "UREA")
        ~interval:(interval_of (Jsx.get opts "interval")))
    (opt opts "datafeed");
  candle_methods chart

let line_chart parent opts =
  let x = match opt opts "x" with Some v -> v | None -> Jsx.arr [||] in
  let y = match opt opts "y" with Some v -> v | None -> Jsx.arr [||] in
  let chart =
    Chart.create ~theme:(theme_of (opt_string opts "theme")) ~renderer:(renderer_of opts)
      ?name:(opt_string opts "name") ~parent (series_of x y)
  in
  let m0 f = Jsx.fn0 f and m1 f = Jsx.wrap1 f and m2 f = Jsx.fn2 f in
  [| ("append", m2 (fun x y -> Chart.append chart (Jsx.to_float x) (Jsx.to_float y); Jsx.null));
       ("setLast", m1 (fun y -> Chart.set_last chart (Jsx.to_float y)));
       ("setData", m2 (fun x y -> Chart.set_series chart (series_of x y); Jsx.null));
       ("fit", m0 (fun () -> Chart.fit chart));
       ("setTheme", m1 (fun t -> Chart.set_theme chart (theme_of (Some (Jsx.to_string t)))));
       ("destroy", m0 (fun () -> Chart.destroy chart)) |]
    |> fun own -> Jsx.obj (Array.append own (common chart))

(* ---- TradingView compatibility ----

   A datafeed written for TradingView's Charting Library (onReady,
   resolveSymbol, getBars, subscribeBars, unsubscribeBars) works as is, and
   [tradecaml.widget] answers the widget calls integrations use most, so an
   existing integration can switch by changing the constructor. *)

let resolution = function
  | Interval.Minutes m -> string_of_int m
  | Hours h -> string_of_int (60 * h)
  | Day -> "1D"
  | Week -> "1W"

let interval_of_resolution v =
  match if Jsx.is_nullish v then "" else Jsx.to_string v with
  | "D" | "1D" -> Interval.Day
  | "W" | "1W" -> Week
  | r -> (
      match int_of_string_opt r with
      | Some m when m >= 60 && m mod 60 = 0 -> Hours (m / 60)
      | Some m when m > 0 -> Minutes m
      | _ -> Option.value (Interval.of_label r) ~default:(Interval.Minutes 1))

let finite v = Jsx.to_bool (Jsx.call (Jsx.get Jsx.global "Number") "isFinite" [| v |])
let num_or v d = if finite v then Jsx.to_float v else d
let length v = Jsx.to_int (Jsx.get v "length")
let at v i = Jsx.call v "at" [| Jsx.int i |]
let now_s () = Jsx.to_float (Jsx.call (Jsx.get Jsx.global "Date") "now" [||]) /. 1000.

(* A TradingView datafeed as a feed. Symbols are resolved once. A history
   page asks for [count] bars back from [before] (countBack, with from/to
   as a hint), and asks again further back while the feed returns fewer
   without saying noData. Bar times are milliseconds there, seconds here. *)
let feed_of_tradingview df =
  let infos = ref [] and next_guid = ref 0 in
  let resolve symbol k =
    match List.find_opt (fun (s, _) -> String.equal s symbol) !infos with
    | Some (_, info) -> k info
    | None ->
        ignore
          (Jsx.call df "resolveSymbol"
             [| Jsx.str symbol;
                Jsx.wrap1 (fun info ->
                    infos := (symbol, info) :: !infos;
                    k info);
                Jsx.wrap1 (fun _ -> k Jsx.null) |])
  in
  let history ~symbol ~interval ~before ~count k =
    resolve symbol (fun info ->
        if Jsx.is_nullish info then k (Bars.create ())
        else begin
          let step = Interval.seconds interval and first = Float.equal before infinity in
          let pages = ref [] and got = ref 0 in
          (* Pages oldest first; strictly increasing times before [before]. *)
          let finish () =
            let all = Bars.create () in
            List.iter
              (fun bars ->
                for i = 0 to length bars - 1 do
                  let b = at bars i in
                  let t = Jsx.fl b "time" /. 1000. in
                  if t < before && (Bars.length all = 0 || t > Bars.last_time all) then
                    Bars.append all ~time:t ~open_:(Jsx.fl b "open") ~high:(Jsx.fl b "high")
                      ~low:(Jsx.fl b "low") ~close:(Jsx.fl b "close") ~volume:(num_or (Jsx.get b "volume") 0.)
                done)
              !pages;
            let n = Bars.length all in
            k (if n > count then Feed.slice all (n - count) n else all)
          in
          let rec page to_ tries =
            let want = count - !got in
            let from = Float.floor (to_ -. (float_of_int want *. step *. 1.5)) in
            let params =
              Jsx.obj
                [| ("from", Jsx.num from); ("to", Jsx.num (Float.floor to_)); ("countBack", Jsx.int want);
                   ("firstDataRequest", Jsx.bool (first && tries = 0)) |]
            in
            ignore
              (Jsx.call df "getBars"
                 [| info; Jsx.str (resolution interval); params;
                    Jsx.fn2 (fun bars meta ->
                        let n = if Jsx.is_nullish bars then 0 else length bars in
                        if n > 0 then begin
                          pages := bars :: !pages;
                          got := !got + n
                        end;
                        let no_data = (not (Jsx.is_nullish meta)) && Jsx.to_bool (Jsx.get meta "noData") in
                        if !got >= count || no_data || tries >= 8 then finish ()
                        else page (if n > 0 then Jsx.fl (at bars 0) "time" /. 1000. else from) (tries + 1);
                        Jsx.null);
                    Jsx.wrap1 (fun _ -> finish ()) |])
          in
          page (if first then Float.ceil (now_s () +. step) else before) 0
        end)
  in
  let subscribe ~symbol ~interval (live : Feed.live) =
    incr next_guid;
    let guid = symbol ^ "_" ^ resolution interval ^ "_" ^ string_of_int !next_guid and on = ref true in
    resolve symbol (fun info ->
        if !on && not (Jsx.is_nullish info) then
          ignore
            (Jsx.call df "subscribeBars"
               [| info; Jsx.str (resolution interval);
                  Jsx.wrap1 (fun b ->
                      live.bar ~time:(Jsx.fl b "time" /. 1000.) ~open_:(Jsx.fl b "open") ~high:(Jsx.fl b "high")
                        ~low:(Jsx.fl b "low") ~close:(Jsx.fl b "close") ~volume:(num_or (Jsx.get b "volume") 0.));
                  Jsx.str guid; Jsx.fn0 ignore |]));
    fun () ->
      if !on then begin
        on := false;
        ignore (Jsx.call df "unsubscribeBars" [| Jsx.str guid |])
      end
  in
  { Feed.symbols = []; history; subscribe }

(* TradingView's chart type numbers. *)
let chart_types =
  Style.
    [ (0, Bars); (1, Candles); (2, Line); (3, Area); (4, Renko); (5, Kagi); (6, Point_figure);
      (7, Line_break); (8, Heikin_ashi); (9, Hollow); (10, Baseline); (12, High_low); (13, Columns);
      (14, Markers); (15, Step); (16, Hlc_area); (19, Volume_candles) ]

(* The numbers among a study's inputs, in order: TradingView passes an
   array or an object of named inputs. *)
let numbers v =
  if Jsx.is_nullish v then []
  else begin
    let vals =
      if Jsx.to_bool (Jsx.call (Jsx.get Jsx.global "Array") "isArray" [| v |]) then v
      else Jsx.call (Jsx.get Jsx.global "Object") "values" [| v |]
    in
    List.filter_map (fun i -> let x = at vals i in if finite x then Some (Jsx.to_float x) else None)
      (List.init (length vals) Fun.id)
  end

(* A TradingView study: an indicator, the visible-range volume profile, or
   volume (always shown). *)
let study name inputs =
  let n = numbers inputs in
  let int k d = match List.nth_opt n k with Some x -> int_of_float x | None -> d in
  let fl k d = match List.nth_opt n k with Some x -> x | None -> d in
  match String.lowercase_ascii name with
  | "moving average" | "ma" | "sma" -> Some (`Ind (Indicator.Sma (int 0 9)))
  | "moving average exponential" | "ema" -> Some (`Ind (Indicator.Ema (int 0 9)))
  | "bollinger bands" | "bb" -> Some (`Ind (Indicator.Bollinger (int 0 20, fl 1 2.)))
  | "relative strength index" | "rsi" -> Some (`Ind (Indicator.Rsi (int 0 14)))
  | "macd" -> Some (`Ind (Indicator.Macd (int 0 12, int 1 26, int 2 9)))
  | "vwap" | "volume weighted average price" -> Some (`Ind Indicator.Vwap)
  | "volume profile visible range" | "vpvr" -> Some `Vp
  | "volume" | "vol" -> Some `Volume
  | _ -> None

let promise f = Jsx.new_ (Jsx.get Jsx.global "Promise") [| Jsx.fn2 (fun ok no -> f ok no; Jsx.null) |]
let resolved v = promise (fun ok _ -> ignore (Jsx.fun_call ok [| v |]))
let call0 f = if not (Jsx.is_nullish f) then ignore (Jsx.fun_call f [||])

(* subscribe(context, callback) and unsubscribe, as TradingView's
   ISubscription; the function fires it. *)
let subscription () =
  let subs = ref [] in
  ( (fun args -> List.iter (fun f -> ignore (Jsx.fun_call f args)) !subs),
    Jsx.obj
      [| ("subscribe", Jsx.fn2 (fun _ f -> subs := f :: !subs; Jsx.null));
         ("unsubscribe", Jsx.fn2 (fun _ f -> subs := List.filter (fun g -> g != f) !subs; Jsx.null));
         ("unsubscribeAll", Jsx.fn2 (fun _ _ -> subs := []; Jsx.null)) |] )

let widget opts =
  let c = match opt opts "container" with Some c -> c | None -> Jsx.get opts "container_id" in
  let parent = if Jsx.is_nullish (Jsx.get c "appendChild") then Jsx.call Jsx.document "getElementById" [| c |] else c in
  let theme s = theme_of (Option.map String.lowercase_ascii s) in
  let chart =
    Chart.create_candles ~theme:(theme (opt_string opts "theme")) ~renderer:(renderer_of opts) ~parent (Bars.create ())
  in
  let df = Jsx.get opts "datafeed" in
  let symbol = ref (Option.value (opt_string opts "symbol") ~default:"") in
  let interval = ref (interval_of_resolution (Jsx.get opts "interval")) in
  let ready = ref false and on_ready = ref [] and after_load = ref [] in
  let fire_symbol, on_symbol = subscription () and fire_interval, on_interval = subscription () in
  Chart.set_on_feed_event chart (function
    | Feed.Loaded ->
        let fs = List.rev (if !ready then !after_load else !on_ready @ !after_load) in
        ready := true;
        on_ready := [];
        after_load := [];
        List.iter (fun f -> f ()) fs
    | _ -> ());
  ignore
    (Jsx.call df "onReady"
       [| Jsx.wrap1 (fun _ -> Chart.connect chart (feed_of_tradingview df) ~symbol:!symbol ~interval:!interval) |]);
  let studies = ref [] and next = ref 0 in
  let add name inputs =
    Option.map
      (fun kind ->
        incr next;
        let entry =
          match kind with
          | `Ind spec -> `Ind (Chart.add_indicator chart spec)
          | `Vp -> Chart.set_volume_profile chart true; `Vp
          | `Volume -> `Volume
        in
        studies := (!next, name, inputs, entry) :: !studies;
        !next)
      (study name inputs)
  in
  let remove id =
    List.iter
      (fun (k, _, _, e) ->
        if Int.equal k id then
          match e with
          | `Ind ind -> Chart.remove_indicator chart ind
          | `Vp -> Chart.set_volume_profile chart false
          | `Volume -> ())
      !studies;
    studies := List.filter (fun (k, _, _, _) -> not (Int.equal k id)) !studies
  in
  let chart_type () =
    let cur = Style.name (Chart.chart_style chart) in
    match List.find_opt (fun (_, st) -> String.equal (Style.name st) cur) chart_types with Some (n, _) -> n | None -> 1
  in
  let set_type v =
    match List.find_opt (fun (n, _) -> Int.equal n (Jsx.to_int v)) chart_types with
    | Some (_, st) -> Chart.set_chart_style chart st
    | None -> Option.iter (Chart.set_chart_style chart) (Style.of_name (Jsx.to_string v))
  in
  (* Load [sym] at [res], then run [f]. *)
  let reload sym res f =
    symbol := sym;
    interval := res;
    after_load := f :: !after_load;
    Chart.set_interval chart res;
    Chart.set_symbol chart sym
  in
  let symbol_info () = Jsx.obj [| ("name", Jsx.str !symbol) |] in
  let api =
    Jsx.obj
      [| ("symbol", Jsx.fn2 (fun _ _ -> Jsx.str !symbol));
         ("resolution", Jsx.fn2 (fun _ _ -> Jsx.str (resolution !interval)));
         ("setSymbol",
          Jsx.fn2 (fun s cb ->
              reload (Jsx.to_string s) !interval (fun () -> call0 cb; fire_symbol [| symbol_info () |]);
              Jsx.null));
         ("setResolution",
          Jsx.fn2 (fun r cb ->
              reload !symbol (interval_of_resolution r) (fun () ->
                  call0 cb;
                  fire_interval [| Jsx.str (resolution !interval) |]);
              Jsx.null));
         ("chartType", Jsx.fn2 (fun _ _ -> Jsx.int (chart_type ())));
         ("setChartType", Jsx.wrap1 set_type);
         ("createStudy",
          Jsx.fn6 (fun name _ _ inputs _ _ ->
              promise (fun ok no ->
                  match add (Jsx.to_string name) inputs with
                  | Some id -> ignore (Jsx.fun_call ok [| Jsx.int id |])
                  | None -> ignore (Jsx.fun_call no [| Jsx.str ("tradecaml: unsupported study " ^ Jsx.to_string name) |]))));
         ("removeEntity", Jsx.wrap1 (fun id -> remove (Jsx.to_int id)));
         ("removeAllStudies", Jsx.fn0 (fun () -> List.iter (fun (k, _, _, _) -> remove k) !studies));
         ("getAllStudies",
          Jsx.fn2 (fun _ _ ->
              Jsx.arr
                (Array.of_list
                   (List.rev_map (fun (k, n, _, _) -> Jsx.obj [| ("id", Jsx.int k); ("name", Jsx.str n) |]) !studies))));
         ("onSymbolChanged", Jsx.fn2 (fun _ _ -> on_symbol));
         ("onIntervalChanged", Jsx.fn2 (fun _ _ -> on_interval));
         ("resetData", Jsx.fn0 (fun () -> reload !symbol !interval ignore)) |]
  in
  let save () =
    Jsx.obj
      [| ("symbol", Jsx.str !symbol); ("interval", Jsx.str (resolution !interval)); ("chartType", Jsx.int (chart_type ()));
         ("studies",
          Jsx.arr
            (Array.of_list (List.rev_map (fun (_, n, i, _) -> Jsx.obj [| ("name", Jsx.str n); ("inputs", i) |]) !studies)));
         ("drawings", Jsx.str (Drawing.to_string (Chart.drawings chart))) |]
  in
  let load st =
    List.iter (fun (k, _, _, _) -> remove k) !studies;
    Option.iter
      (fun ss ->
        for i = 0 to length ss - 1 do
          let s = at ss i in
          ignore (add (Jsx.to_string (Jsx.get s "name")) (Jsx.get s "inputs"))
        done)
      (opt st "studies");
    Option.iter set_type (opt st "chartType");
    let res = match opt st "interval" with Some v -> interval_of_resolution v | None -> !interval in
    reload (Option.value (opt_string st "symbol") ~default:!symbol) res (fun () ->
        Option.iter (fun d -> Chart.set_drawings chart (Drawing.of_string d)) (opt_string st "drawings"))
  in
  Jsx.obj
    [| ("onChartReady", Jsx.wrap1 (fun f -> if !ready then call0 f else on_ready := (fun () -> call0 f) :: !on_ready));
       ("headerReady", Jsx.fn2 (fun _ _ -> resolved Jsx.null));
       ("activeChart", Jsx.fn2 (fun _ _ -> api));
       ("chart", Jsx.fn2 (fun _ _ -> api));
       ("setSymbol",
        Jsx.fn6 (fun s r cb _ _ _ ->
            reload (Jsx.to_string s) (interval_of_resolution r) (fun () -> call0 cb);
            Jsx.null));
       ("changeTheme",
        Jsx.fn2 (fun t _ ->
            Chart.set_theme chart (theme (Some (Jsx.to_string t)));
            resolved Jsx.null));
       ("save", Jsx.wrap1 (fun cb -> ignore (Jsx.fun_call cb [| save () |])));
       ("load", Jsx.wrap1 load);
       ("remove", Jsx.fn0 (fun () -> Chart.destroy chart));
       ("tradecaml", candle_methods chart) |]

let () =
  Jsx.set Jsx.global "tradecaml"
    (Jsx.obj
       [| ("lineChart", Jsx.fn2 line_chart); ("candleChart", Jsx.fn2 candle_chart);
          ("syntheticFeed", Jsx.fn2 (fun _ _ -> synthetic_feed ()));
          ("widget", Jsx.fn2 (fun o _ -> widget o));
          ("version", Jsx.str "0.3.0") |])
