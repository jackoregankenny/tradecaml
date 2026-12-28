(* Kinds of chart, on live Bitcoin prices from Binance's public market data
   (see Binance). The line under each chart says what it is doing right now. *)

open Tradecaml
open Tradecaml_web
open Demo_page

let count n = Text.group (string_of_int n)

let symbol = "BTCUSDT"

(* The line under each chart, refreshed twice a second. *)
let stats = ref []
let stat id f = stats := (id ^ "-stat", f) :: !stats

let candles ?(feed = Binance.feed ()) ?visible_bars ~interval id =
  let c =
    Chart.create_candles ~theme ?visible_bars ~name:(symbol ^ " · " ^ Interval.label interval)
      ~parent:(element id) (Bars.create ())
  in
  Chart.connect c feed ~symbol ~interval;
  c

let work c =
  let ms = (Frame_stats.summary (Chart.stats c).work).p50 in
  if Float.is_nan ms then "" else " · " ^ Text.fixed 2 ms ^ " ms a frame"

(* Older candles load as you scroll left, and trades arrive live. *)
let section_candles () =
  let c = candles ~interval:(Interval.Minutes 1) "candles" in
  stat "candles" (fun () ->
      let m = Chart.model c and o = Model.candles (Chart.model c) in
      count (Model.length m) ^ " candles loaded · " ^ count (Candles.visible o) ^ " in view, drawn as "
      ^ count (Candles.drawn o) ^ work c)

(* Two indicators that come with the library, and one made here. *)
let atr p =
  Indicator.Custom
    { name = "ATR " ^ string_of_int p; outputs = [| ("ATR", Indicator.Line) |]; hidden = 1;
      overlay = false; range = None; levels = [||]; warmup = p;
      compute =
        (fun b ~outs ~hidden ~from ~n ->
          Kernel.true_range ~high:(Bars.unsafe_high b) ~low:(Bars.unsafe_low b)
            ~close:(Bars.unsafe_close b) ~dst:hidden.(0) ~from ~n;
          Kernel.rma ~src:hidden.(0) ~dst:outs.(0) ~first:0 ~p ~from ~n) }

let section_studies () =
  let c = candles ~interval:(Interval.Minutes 5) "studies" in
  List.iter (fun s -> ignore (Chart.add_indicator c s)) [ Indicator.Bollinger (20, 2.); Vwap; atr 14 ];
  stat "studies" (fun () ->
      String.concat ", " (List.map Indicator.name (Chart.indicators c))
      ^ " · each trade updates only the newest value" ^ work c)

(* Live trades as dots, and buying minus selling as a line in its own pane. *)
let section_tracks () =
  let buys = Track.create ~name:"Buyers" ~overlay:true Track.Buys in
  let sells = Track.create ~name:"Sellers" ~overlay:true Track.Sells in
  let cvd = Track.create ~name:"Buying minus selling" ~overlay:false Track.Line in
  let delta = ref 0. and trades = ref 0 in
  let on_trade ~time ~price ~qty ~buy =
    Track.add (if buy then buys else sells) ~time price;
    delta := !delta +. (if buy then qty else -.qty);
    Track.add cvd ~time !delta;
    incr trades
  in
  let c = candles ~feed:(Binance.feed ~on_trade ()) ~visible_bars:24 ~interval:(Interval.Minutes 1) "tracks" in
  List.iter (Chart.add_track c) [ buys; sells; cvd ];
  stat "tracks" (fun () ->
      count !trades ^ " trades since you opened this page · " ^ Text.fixed 3 !delta ^ " BTC" ^ work c)

(* How much traded at each price inside a candle, split by who was in a hurry. *)
let section_footprint () =
  let c = candles ~visible_bars:8 ~interval:(Interval.Minutes 1) "footprint" in
  Chart.set_chart_style c Style.Footprint;
  stat "footprint" (fun () ->
      "Trades since you opened this page. Earlier minutes stay as candles" ^ work c)

let section_depth () =
  let c = candles ~visible_bars:16 ~interval:(Interval.Minutes 1) "depth" in
  Chart.set_chart_style c Heatmap;
  let book = ref None and count = ref 0 in
  Binance.depth ~symbol (fun d ->
      let b = Model.bars (Chart.source c) in
      if Bars.length b > 0 then begin
        let bk = match !book with
          | Some bk -> bk
          | None ->
              let bk = Book.create ~tick:1. ~row0:(int_of_float (Bars.last_close b) - 1024) ~rows:2048 b in
              Chart.set_book c bk;
              book := Some bk;
              bk
        in
        Book.record bk d;
        incr count;
        Chart.invalidate c
      end);
  stat "depth" (fun () -> string_of_int !count ^ " pictures of the order book so far · one dollar a row")

let section_example () =
  let b = Gen.bars 300 in
  let show id style visible_bars =
    let c = Chart.create_candles ~theme ~visible_bars ~name:"Made-up market" ~parent:(element id) b in
    Chart.set_trades c (Gen.synthetic_trades b);
    Chart.set_chart_style c style;
    c
  in
  Chart.set_book (show "example-book" Heatmap 110) (Gen.synthetic_book b);
  ignore (show "example-trades" Footprint 8)

(* How much traded at each price on each day. *)
let section_sessions () =
  let c = candles ~interval:(Interval.Minutes 5) "sessions" in
  Chart.set_chart_style c Style.Svp;
  stat "sessions" (fun () ->
      count (Model.length (Chart.model c)) ^ " five-minute candles · days run midnight to midnight UTC" ^ work c)

(* The same prices as the line chart above it, small enough for a table cell. *)
let spark line =
  let row = Jsx.el "div" in
  Jsx.set row "className" (Jsx.str "stat");
  List.iter (fun (k, v) -> Jsx.style row k v)
    [ ("display", "flex"); ("alignItems", "center"); ("gap", "12px"); ("borderTop", "1px solid var(--line)") ];
  let box = Jsx.el "div" in
  List.iter (fun (k, v) -> Jsx.style box k v) [ ("width", "160px"); ("height", "32px"); ("flex", "none") ];
  let label = Jsx.el "span" in
  Jsx.set label "textContent" (Jsx.str "Spark: the same prices, small enough for a table cell");
  Jsx.append_child row box;
  Jsx.append_child row label;
  let section = Jsx.get (element "lines") "parentNode" in
  Jsx.append_child section row;
  ignore (Spark.create ~theme ~parent:box line)

(* A long line, drawn from at most four points for each column of pixels. *)
let section_lines () =
  (* A line chart needs its points up front: create it when they arrive. *)
  let chart = ref None in
  Binance.history ~symbol ~interval:(Interval.Minutes 1) ~before:infinity ~count:20_000 (fun b ->
      let line = Series.create () in
      for i = 0 to Bars.length b - 1 do Series.append line (Bars.time b i) (Bars.close b i) done;
      let c = Chart.create ~theme ~name:(symbol ^ " · closing prices") ~parent:(element "lines") line in
      Chart.fit c;
      chart := Some c;
      spark line);
  stat "lines" (fun () ->
      match !chart with
      | None -> "Loading 20,000 prices…"
      | Some c ->
          let lod = Model.lod (Chart.model c) in
          count (Lod.visible lod) ^ " prices in view, drawn with " ^ count (Lod.length lod) ^ " points" ^ work c)

let () =
  Binance.failed := (fun () -> Jsx.set (element "offline") "hidden" (Jsx.bool false));
  section_candles ();
  section_studies ();
  section_tracks ();
  section_footprint ();
  section_depth ();
  section_example ();
  section_sessions ();
  section_lines ();
  ignore
    (Jsx.call Jsx.window "setInterval"
       [| Jsx.fn0 (fun () -> List.iter (fun (id, f) -> text id (f ())) !stats); Jsx.int 500 |])
