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
     //     subscribe(symbol, interval, onTrade(time, price, volume, side?)) -> unsubscribe }
     const live = tradecaml.candleChart(el, { datafeed: feed, symbol: "UREA", interval: "5m" });
     live.setSymbol("DAP"); live.setInterval("1H"); live.onFeedEvent(name => ...);
     live.setStyle("heikin-ashi");  // candles hollow bars heikin-ashi line area baseline
     live.setVolumeProfile(true);   // visible-range volume profile

     // A drop-in for TradingView's Charting Library widget, on a datafeed
     // written for it (see docs/api.md):
     const widget = new tradecaml.widget({ container, datafeed, symbol: "ACME", interval: "5" });
     widget.onChartReady(() => widget.activeChart().createStudy("MACD"));
     widget.setLayout("4"); widget.setSync({ time: true });  // four linked charts *)

open Tradecaml
open Tradecaml_web

external geti : Jsx.t -> int -> float = "caml_js_get"

let opt o k = let v = Jsx.get o k in if Jsx.is_nullish v then None else Some v
let opt_string o k = Option.map Jsx.to_string (opt o k)
let theme_of = function Some "light" -> Theme.light | _ -> Theme.dark

(* The caller's array, typed or not, copied so a whole column can be handed
   over at once: at a million bars that beats appending them one by one. *)
let floats a n =
  let f = Float.Array.create n in
  for i = 0 to n - 1 do Float.Array.unsafe_set f i (geti a i) done;
  f

let series_of x y =
  let n = Jsx.to_int (Jsx.get x "length") in
  if Jsx.to_int (Jsx.get y "length") <> n then invalid_arg "tradecaml: x and y differ in length";
  Series.of_arrays (floats x n) (floats y n)

let column o k n =
  let a = match opt o k with Some v -> v | None -> Jsx.arr [||] in
  if Jsx.to_int (Jsx.get a "length") <> n then invalid_arg ("tradecaml: " ^ k ^ " length differs");
  a

let bars_of o =
  let time = match opt o "time" with Some v -> v | None -> Jsx.arr [||] in
  let n = Jsx.to_int (Jsx.get time "length") in
  let op = column o "open" n and hi = column o "high" n and lo = column o "low" n in
  let cl = column o "close" n and vo = column o "volume" n in
  Bars.of_arrays ~time:(floats time n) ~open_:(floats op n) ~high:(floats hi n) ~low:(floats lo n)
    ~close:(floats cl n) ~volume:(floats vo n)

let scale_of s =
  match Jsx.to_string s with
  | "log" -> Model.Log
  | "percent" -> Model.Percent
  | "indexed" -> Model.Indexed
  | _ -> Model.Linear

(* An unknown name raises: showing UTC under another name would mislead. *)
let zone_of name =
  match name with
  | "Etc/UTC" -> Zone.utc
  | _ -> ( match Zone.find name with Some z -> z | None -> invalid_arg ("tradecaml: unknown time zone " ^ name))

let set_zone chart opts key = Option.iter (fun s -> Chart.set_time_zone chart (zone_of s)) (opt_string opts key)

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
     ("setTimeZone", Jsx.wrap1 (fun s -> Chart.set_time_zone chart (zone_of (Jsx.to_string s))));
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

let trade_side v =
  if Jsx.is_nullish v then Trades.Unknown
  else match Jsx.to_string v with
    | "buy" -> Trades.Buy | "sell" -> Sell | "unknown" -> Unknown
    | _ -> invalid_arg "tradecaml: invalid side"

(* Exchanges often send numbers as strings, and JavaScript would join two
   sizes, "2" and "3", into "23". *)
let finite v = Jsx.to_bool (Jsx.call (Jsx.get Jsx.global "Number") "isFinite" [| v |])
let number v = if finite v then Jsx.to_float v else invalid_arg "tradecaml: expected a finite number"

let integer v =
  let n = Jsx.to_int v in
  if float_of_int n <> number v then invalid_arg "tradecaml: expected integer";
  n

let trades_of a =
  let tape = Trades.create () in
  for i = 0 to integer (Jsx.get a "length") - 1 do
    let p = Jsx.get a (string_of_int i) in
    let field k = number (Jsx.get p k) in
    Trades.append tape ~time:(field "time") ~price:(field "price") ~size:(field "size")
      ~side:(trade_side (Jsx.get p "side"))
  done;
  tape

(* A JS datafeed: { history(symbol, interval, before, count, done(bars)),
   subscribe(symbol, interval, onTrade(time, price, volume, side?)) -> unsubscribe }.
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
               Jsx.fn6 (fun t p v side _ _ ->
                   live.trade_with_side ~side:(trade_side side) ~time:(number t) ~price:(number p) ~volume:(number v);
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
                { trade_with_side = (fun ~side:_ ~time:_ ~price:_ ~volume:_ -> assert false);
                  trade = (fun ~time ~price ~volume -> ignore (Jsx.fun_call f [| Jsx.num time; Jsx.num price; Jsx.num volume |]));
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
  let lots = ref [||] in
  let record_depth tick row0 sizes _ _ _ =
    let bars = Model.bars (Chart.source chart) and tick = f tick and row0 = integer row0 in
    let rows = integer (Jsx.get sizes "length") in
    let book = match Chart.book chart with
      | Some b ->
          if tick <> Book.tick b || row0 <> Book.row0 b || rows <> Book.rows b then
            invalid_arg "tradecaml: depth grid changed";
          b
      | None -> Book.create ~tick ~row0 ~rows bars
    in
    if Array.length !lots <> rows then lots := Array.make rows 0;
    for i = 0 to rows - 1 do !lots.(i) <- integer (Jsx.get sizes (string_of_int i)) done;
    Book.record_rows book !lots;
    if Option.is_none (Chart.book chart) then Chart.set_book chart book else Chart.invalidate chart;
    Jsx.null
  in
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
       ("tick", Jsx.fn6 (fun p v side _ _ _ ->
           Chart.tick ~side:(trade_side side) chart ~price:(number p) ~volume:(number v); Jsx.null));
       ("recordDepth", Jsx.fn6 record_depth);
       ("setTrades", m2 (fun a tick ->
           Chart.set_trades ?tick:(if Jsx.is_nullish tick then None else Some (number tick)) chart (trades_of a);
           Jsx.null));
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
  set_zone chart opts "timeZone";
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
  set_zone chart opts "timeZone";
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

(* Multi-chart layouts, by TradingView's names: CSS grid areas, one letter
   per chart. *)
let layouts =
  [ ("s", [ "a" ]); ("2h", [ "a b" ]); ("2v", [ "a"; "b" ]); ("3h", [ "a b c" ]); ("3v", [ "a"; "b"; "c" ]);
    ("2-1", [ "a b"; "c c" ]); ("1-2", [ "a a"; "b c" ]); ("3s", [ "a b"; "a c" ]);
    ("1-3", [ "a a a"; "b c d" ]); ("4", [ "a b"; "c d" ]); ("6", [ "a b c"; "d e f" ]);
    ("8", [ "a b c d"; "e f g h" ]) ]


let styles el = List.iter (fun (k, v) -> Jsx.style el k v)

type entry = Ind of Indicator.t | Vp | Volume

(* One chart of a layout, with the state TradingView's chart API reads. *)
type cell = {
  box : Jsx.t;
  ring : Jsx.t;  (* outlines the active chart *)
  chart : Chart.t;
  mutable symbol : string;
  mutable interval : Interval.t;
  mutable after_load : (unit -> unit) list;
  mutable studies : (int * string * Jsx.t * entry) list;
  mutable next : int;
  fire_symbol : Jsx.t array -> unit;  (* onSymbolChanged *)
  fire_interval : Jsx.t array -> unit;
  mutable api : Jsx.t;
}

let widget opts =
  let c = match opt opts "container" with Some c -> c | None -> Jsx.get opts "container_id" in
  let parent = if Jsx.is_nullish (Jsx.get c "appendChild") then Jsx.call Jsx.document "getElementById" [| c |] else c in
  let theme s = theme_of (Option.map String.lowercase_ascii s) in
  (* Pages written for TradingView may name a zone we don't ship. Say so, and keep working. *)
  let zone =
    match opt_string opts "timezone" with
    | None -> Zone.utc
    | Some s -> (
        try zone_of s
        with Invalid_argument e ->
          ignore (Jsx.call (Jsx.get Jsx.global "console") "warn" [| Jsx.str (e ^ ", showing UTC") |]);
          Zone.utc)
  in
  let th = ref (theme (opt_string opts "theme")) in
  let grid = Jsx.el "div" in
  styles grid [ ("display", "grid"); ("width", "100%"); ("height", "100%"); ("gap", "1px") ];
  Jsx.append_child parent grid;
  let df = Jsx.get opts "datafeed" in
  let feed = feed_of_tradingview df and connected = ref false in
  let cells = ref [||] and active = ref 0 and layout = ref "s" in
  (* Linking, as TradingView's layout toolbar: crosshair on by default. *)
  let sync_opt k d = match opt opts "sync" with Some o -> Option.fold ~none:d ~some:Jsx.to_bool (opt o k) | None -> d in
  let link_symbol = ref (sync_opt "symbol" false) and link_interval = ref (sync_opt "interval" false) in
  let link_cross = ref (sync_opt "crosshair" true) and link_time = ref (sync_opt "time" false) in
  let ready = ref false and on_ready = ref [] and events = ref [] in
  let emit name args = List.iter (fun (n, f) -> if String.equal n name then ignore (Jsx.fun_call f args)) !events in
  let others cl f = Array.iter (fun o -> if o != cl then f o) !cells in
  let index cl = let k = ref 0 in Array.iteri (fun j o -> if o == cl then k := j) !cells; !k in
  let paint () =
    let accent = Theme.css !th.line and edge = Theme.css !th.border in
    Jsx.style grid "background" edge;
    Array.iteri
      (fun j cl ->
        Jsx.style cl.ring "borderColor" (if j = !active && Array.length !cells > 1 then accent else "transparent"))
      !cells
  in
  let set_active k =
    if k <> !active && k >= 0 && k < Array.length !cells then begin
      active := k;
      paint ();
      emit "activeChartChanged" [| Jsx.int k |]
    end
  in
  let loaded cl =
    (* A chart joining a time-linked layout takes the others' range. *)
    (if !link_time then
       let has o = o != cl && Model.has_data (Chart.model o.chart) in
       let act = !cells.(!active) in
       match if has act then Some act else List.find_opt has (Array.to_list !cells) with
       | Some o -> let from, until = Chart.time_range o.chart in Chart.set_time_range cl.chart ~from ~until
       | None -> ());
    let fs = List.rev cl.after_load @ (if !ready then [] else List.rev !on_ready) in
    ready := true;
    on_ready := [];
    cl.after_load <- [];
    List.iter (fun f -> f ()) fs
  in
  let add cl name inputs =
    Option.map
      (fun kind ->
        cl.next <- cl.next + 1;
        let entry =
          match kind with
          | `Ind spec -> Ind (Chart.add_indicator cl.chart spec)
          | `Vp -> Chart.set_volume_profile cl.chart true; Vp
          | `Volume -> Volume
        in
        cl.studies <- (cl.next, name, inputs, entry) :: cl.studies;
        cl.next)
      (study name inputs)
  in
  let remove cl id =
    List.iter
      (fun (k, _, _, e) ->
        if Int.equal k id then
          match e with
          | Ind ind -> Chart.remove_indicator cl.chart ind
          | Vp -> Chart.set_volume_profile cl.chart false
          | Volume -> ())
      cl.studies;
    cl.studies <- List.filter (fun (k, _, _, _) -> not (Int.equal k id)) cl.studies
  in
  let chart_type cl =
    let cur = Style.name (Chart.chart_style cl.chart) in
    match List.find_opt (fun (_, st) -> String.equal (Style.name st) cur) chart_types with Some (n, _) -> n | None -> 1
  in
  let set_type cl v =
    match List.find_opt (fun (n, _) -> Int.equal n (Jsx.to_int v)) chart_types with
    | Some (_, st) -> Chart.set_chart_style cl.chart st
    | None -> Option.iter (Chart.set_chart_style cl.chart) (Style.of_name (Jsx.to_string v))
  in
  (* Load [sym] at [res] in one chart, then run [f]. *)
  let reload cl sym res f =
    cl.symbol <- sym;
    cl.interval <- res;
    cl.after_load <- f :: cl.after_load;
    if !connected then Chart.set_symbol cl.chart sym ~interval:res
  in
  (* ... and in every linked chart: [f] runs for each chart that changed. *)
  let change cl ?sym ?res f =
    let sym = Option.value sym ~default:cl.symbol and res = Option.value res ~default:cl.interval in
    let sym_changed = not (String.equal sym cl.symbol) in
    let res_changed = not (Interval.equal res cl.interval) in
    reload cl sym res (fun () -> f cl);
    others cl (fun o ->
        let sym = if sym_changed && !link_symbol then sym else o.symbol in
        let res = if res_changed && !link_interval then res else o.interval in
        if not (String.equal sym o.symbol && Interval.equal res o.interval) then
          reload o sym res (fun () -> f o))
  in
  let save_chart cl =
    Jsx.obj
      [| ("symbol", Jsx.str cl.symbol); ("interval", Jsx.str (resolution cl.interval));
         ("chartType", Jsx.int (chart_type cl));
         ("studies",
          Jsx.arr
            (Array.of_list (List.rev_map (fun (_, n, i, _) -> Jsx.obj [| ("name", Jsx.str n); ("inputs", i) |]) cl.studies)));
         ("drawings", Jsx.str (Drawing.to_string (Chart.drawings cl.chart))) |]
  in
  let load_chart cl st =
    List.iter (fun (k, _, _, _) -> remove cl k) cl.studies;
    Option.iter
      (fun ss ->
        for i = 0 to length ss - 1 do
          let s = at ss i in
          ignore (add cl (Jsx.to_string (Jsx.get s "name")) (Jsx.get s "inputs"))
        done)
      (opt st "studies");
    Option.iter (set_type cl) (opt st "chartType");
    let res = match opt st "interval" with Some v -> interval_of_resolution v | None -> cl.interval in
    reload cl (Option.value (opt_string st "symbol") ~default:cl.symbol) res (fun () ->
        Option.iter (fun d -> Chart.set_drawings cl.chart (Drawing.of_string d)) (opt_string st "drawings"))
  in
  let chart_api cl on_symbol on_interval =
    let symbol_info o = Jsx.obj [| ("name", Jsx.str o.symbol) |] in
    Jsx.obj
      [| ("symbol", Jsx.fn2 (fun _ _ -> Jsx.str cl.symbol));
         ("resolution", Jsx.fn2 (fun _ _ -> Jsx.str (resolution cl.interval)));
         ("setSymbol",
          Jsx.fn2 (fun s cb ->
              change cl ~sym:(Jsx.to_string s) (fun o ->
                  if o == cl then call0 cb;
                  o.fire_symbol [| symbol_info o |]);
              Jsx.null));
         ("setResolution",
          Jsx.fn2 (fun r cb ->
              change cl ~res:(interval_of_resolution r) (fun o ->
                  if o == cl then call0 cb;
                  o.fire_interval [| Jsx.str (resolution o.interval) |]);
              Jsx.null));
         ("getVisibleRange",
          Jsx.fn2 (fun _ _ ->
              let from, until = Chart.time_range cl.chart in
              Jsx.obj [| ("from", Jsx.num from); ("to", Jsx.num until) |]));
         ("setVisibleRange",
          Jsx.fn2 (fun r _ ->
              let from = Jsx.fl r "from" and until = Jsx.fl r "to" in
              Chart.set_time_range cl.chart ~from ~until;
              if !link_time then others cl (fun o -> Chart.set_time_range o.chart ~from ~until);
              resolved Jsx.null));
         ("chartType", Jsx.fn2 (fun _ _ -> Jsx.int (chart_type cl)));
         ("setChartType", Jsx.wrap1 (set_type cl));
         ("createStudy",
          Jsx.fn6 (fun name _ _ inputs _ _ ->
              promise (fun ok no ->
                  match add cl (Jsx.to_string name) inputs with
                  | Some id -> ignore (Jsx.fun_call ok [| Jsx.int id |])
                  | None -> ignore (Jsx.fun_call no [| Jsx.str ("tradecaml: unsupported study " ^ Jsx.to_string name) |]))));
         ("removeEntity", Jsx.wrap1 (fun id -> remove cl (Jsx.to_int id)));
         ("removeAllStudies", Jsx.fn0 (fun () -> List.iter (fun (k, _, _, _) -> remove cl k) cl.studies));
         ("getAllStudies",
          Jsx.fn2 (fun _ _ ->
              Jsx.arr
                (Array.of_list
                   (List.rev_map (fun (k, n, _, _) -> Jsx.obj [| ("id", Jsx.int k); ("name", Jsx.str n) |]) cl.studies))));
         ("onSymbolChanged", Jsx.fn2 (fun _ _ -> on_symbol));
         ("onIntervalChanged", Jsx.fn2 (fun _ _ -> on_interval));
         ("resetData", Jsx.fn0 (fun () -> reload cl cl.symbol cl.interval ignore));
         ("tradecaml", candle_methods cl.chart) |]
  in
  let make_cell sym res =
    let box = Jsx.el "div" and ring = Jsx.el "div" in
    styles box [ ("position", "relative"); ("minWidth", "0"); ("minHeight", "0"); ("overflow", "hidden") ];
    styles ring
      [ ("position", "absolute"); ("inset", "0"); ("pointerEvents", "none"); ("zIndex", "3");
        ("border", "1px solid transparent") ];
    Jsx.append_child grid box;
    let chart = Chart.create_candles ~theme:!th ~renderer:(renderer_of opts) ~parent:box (Bars.create ()) in
    Chart.set_time_zone chart zone;
    Jsx.append_child box ring;
    let fire_symbol, on_symbol = subscription () and fire_interval, on_interval = subscription () in
    let cl =
      { box; ring; chart; symbol = sym; interval = res; after_load = []; studies = []; next = 0; fire_symbol;
        fire_interval; api = Jsx.null }
    in
    cl.api <- chart_api cl on_symbol on_interval;
    Chart.set_on_feed_event chart (function Feed.Loaded -> loaded cl | _ -> ());
    Chart.set_on_hover chart (fun _ ->
        if !link_cross then others cl (fun o -> Chart.set_sync_time o.chart (Chart.hover_time chart)));
    Chart.set_on_view chart (fun () ->
        if !link_time && Model.has_data (Chart.model chart) then begin
          let from, until = Chart.time_range chart in
          others cl (fun o -> Chart.set_time_range o.chart ~from ~until)
        end);
    Jsx.listen box "pointerdown" (fun _ -> set_active (index cl));
    if !connected then Chart.connect chart feed ~symbol:sym ~interval:res;
    cl
  in
  let set_layout name =
    match List.find_opt (fun (n, _) -> String.equal n name) layouts with
    | None -> ()
    | Some (n, rows) ->
        let count =
          List.fold_left
            (fun m r -> String.fold_left (fun m ch -> if Char.equal ch ' ' then m else Int.max m (Char.code ch - 96)) m r)
            0 rows
        in
        let cur = !cells in
        let base = cur.(!active) in
        let keep = Int.min count (Array.length cur) in
        for j = keep to Array.length cur - 1 do
          Chart.destroy cur.(j).chart;
          Jsx.remove cur.(j).box
        done;
        (* New charts open on the active chart's symbol and interval. *)
        cells := Array.init count (fun j -> if j < keep then cur.(j) else make_cell base.symbol base.interval);
        let repeat k = "repeat(" ^ string_of_int k ^ ", minmax(0, 1fr))" in
        styles grid
          [ ("gridTemplateAreas", String.concat " " (List.map (fun r -> "'" ^ r ^ "'") rows));
            ("gridTemplateColumns", repeat (List.length (String.split_on_char ' ' (List.hd rows))));
            ("gridTemplateRows", repeat (List.length rows)) ];
        Array.iteri (fun j cl -> Jsx.style cl.box "gridArea" (String.make 1 (Char.chr (97 + j)))) !cells;
        if !active >= count then active := 0;
        let was = !layout in
        layout := n;
        paint ();
        if not (String.equal was n) then emit "layout_changed" [||]
  in
  cells := [| make_cell (Option.value (opt_string opts "symbol") ~default:"") (interval_of_resolution (Jsx.get opts "interval")) |];
  set_layout (Option.value (opt_string opts "layout") ~default:"s");
  ignore
    (Jsx.call df "onReady"
       [| Jsx.wrap1 (fun _ ->
              connected := true;
              Array.iter (fun cl -> Chart.connect cl.chart feed ~symbol:cl.symbol ~interval:cl.interval) !cells) |]);
  let bool_of o k d = Option.fold ~none:d ~some:Jsx.to_bool (opt o k) in
  Jsx.obj
    [| ("onChartReady", Jsx.wrap1 (fun f -> if !ready then call0 f else on_ready := (fun () -> call0 f) :: !on_ready));
       ("headerReady", Jsx.fn2 (fun _ _ -> resolved Jsx.null));
       ("activeChart", Jsx.fn2 (fun _ _ -> !cells.(!active).api));
       ("chart",
        Jsx.fn2 (fun i _ -> let k = if Jsx.is_nullish i then !active else Jsx.to_int i in !cells.(k).api));
       ("activeChartIndex", Jsx.fn2 (fun _ _ -> Jsx.int !active));
       ("setActiveChart", Jsx.wrap1 (fun i -> set_active (Jsx.to_int i)));
       ("chartsCount", Jsx.fn2 (fun _ _ -> Jsx.int (Array.length !cells)));
       ("layout", Jsx.fn2 (fun _ _ -> Jsx.str !layout));
       ("setLayout", Jsx.wrap1 (fun l -> set_layout (Jsx.to_string l)));
       (* Linking, which TradingView sets from its toolbar. *)
       ("sync",
        Jsx.fn2 (fun _ _ ->
            Jsx.obj
              [| ("symbol", Jsx.bool !link_symbol); ("interval", Jsx.bool !link_interval);
                 ("crosshair", Jsx.bool !link_cross); ("time", Jsx.bool !link_time) |]));
       ("setSync",
        Jsx.wrap1 (fun o ->
            link_symbol := bool_of o "symbol" !link_symbol;
            link_interval := bool_of o "interval" !link_interval;
            link_cross := bool_of o "crosshair" !link_cross;
            link_time := bool_of o "time" !link_time;
            if not !link_cross then Array.iter (fun cl -> Chart.set_sync_time cl.chart nan) !cells));
       ("subscribe", Jsx.fn2 (fun name f -> events := (Jsx.to_string name, f) :: !events; Jsx.null));
       ("unsubscribe",
        Jsx.fn2 (fun name f ->
            events := List.filter (fun (n, g) -> not (String.equal n (Jsx.to_string name) && g == f)) !events;
            Jsx.null));
       ("setSymbol",
        Jsx.fn6 (fun s r cb _ _ _ ->
            let cl = !cells.(!active) in
            change cl ~sym:(Jsx.to_string s) ~res:(interval_of_resolution r) (fun o -> if o == cl then call0 cb);
            Jsx.null));
       ("changeTheme",
        Jsx.fn2 (fun t _ ->
            th := theme (Some (Jsx.to_string t));
            Array.iter (fun cl -> Chart.set_theme cl.chart !th) !cells;
            paint ();
            resolved Jsx.null));
       (* The first chart's state at the top level, as a single-chart
          layout saves it, and every chart's under [charts]. *)
       ("save",
        Jsx.wrap1 (fun cb ->
            let st = save_chart !cells.(0) in
            Jsx.set st "layout" (Jsx.str !layout);
            Jsx.set st "charts" (Jsx.arr (Array.map save_chart !cells));
            ignore (Jsx.fun_call cb [| st |])));
       ("load",
        Jsx.wrap1 (fun st ->
            match opt st "charts" with
            | Some charts ->
                set_layout (Option.value (opt_string st "layout") ~default:!layout);
                Array.iteri (fun j cl -> if j < length charts then load_chart cl (at charts j)) !cells
            | None -> load_chart !cells.(0) st));
       ("remove", Jsx.fn0 (fun () -> Array.iter (fun cl -> Chart.destroy cl.chart) !cells; Jsx.remove grid));
       ("tradecaml", candle_methods !cells.(0).chart) |]

let () =
  Jsx.set Jsx.global "tradecaml"
    (Jsx.obj
       [| ("lineChart", Jsx.fn2 line_chart); ("candleChart", Jsx.fn2 candle_chart);
          ("syntheticFeed", Jsx.fn2 (fun _ _ -> synthetic_feed ()));
          ("widget", Jsx.fn2 (fun o _ -> widget o));
          ("version", Jsx.str "0.4.0") |])
