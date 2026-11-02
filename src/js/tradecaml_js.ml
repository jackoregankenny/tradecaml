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
     live.setVolumeProfile(true);   // visible-range volume profile *)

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
      m1 (fun f -> Chart.set_on_drawings_change chart (fun () -> ignore (Jsx.call f "call" [| Jsx.null |])))) |]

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
      (fun ~symbol ~interval f ->
        let unsub =
          Jsx.call o "subscribe"
            [| Jsx.str symbol; Jsx.str (Interval.label interval);
               Jsx.fn6 (fun t p v _ _ _ ->
                   f ~time:(Jsx.to_float t) ~price:(Jsx.to_float p) ~volume:(Jsx.to_float v);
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
                (fun ~time ~price ~volume -> ignore (Jsx.fun_call f [| Jsx.num time; Jsx.num price; Jsx.num volume |]))
            in
            Jsx.fn0 stop)) |]

let event_name = function
  | Feed.Loading -> "loading" | Feed.Loaded -> "loaded" | Feed.Prepended _ -> "prepended"
  | Feed.Live -> "live"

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

let () =
  Jsx.set Jsx.global "tradecaml"
    (Jsx.obj
       [| ("lineChart", Jsx.fn2 line_chart); ("candleChart", Jsx.fn2 candle_chart);
          ("syntheticFeed", Jsx.fn2 (fun _ _ -> synthetic_feed ()));
          ("version", Jsx.str "0.2.0") |])
