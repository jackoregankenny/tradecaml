(* The live sections of the gallery use BTC/USDT from
   Binance's public market data (see Binance). Each section's stat line
   reads the engine as it runs. *)

open Tradecaml
open Tradecaml_web

let by_id id = Jsx.call Jsx.document "getElementById" [| Jsx.str id |]
let set_text e s = Jsx.set e "textContent" (Jsx.str s)
let count n = Text.number ~decimals:0 (float_of_int n)
let ms v = Text.fixed 3 v

let theme =
  let mq = Jsx.call Jsx.window "matchMedia" [| Jsx.str "(prefers-color-scheme: dark)" |] in
  if Jsx.to_bool (Jsx.get mq "matches") then Theme.dark else Theme.light

let symbol = "BTCUSDT"

(* Stat lines, refreshed off the frame path. *)
let stats = ref []
let stat id f = stats := (by_id (id ^ "-stat"), f) :: !stats

let candles ?(feed = Binance.feed ()) ?visible_bars ~interval id =
  let c =
    Chart.create_candles ~theme ?visible_bars ~name:(symbol ^ " · " ^ Interval.label interval)
      ~parent:(by_id id) (Bars.create ())
  in
  Chart.connect c feed ~symbol ~interval;
  c

let work c = (Frame_stats.summary (Chart.stats c).work).p50

(* colstore, downsample, engine: candles from paged history plus live
   trades; zoomed out, bars merge into groups that are cached per level. *)
let section_candles () =
  let c = candles ~interval:(Interval.Minutes 1) "candles" in
  stat "candles" (fun () ->
      let m = Chart.model c and o = Model.candles (Chart.model c) in
      count (Model.length m) ^ " bars loaded (scroll left for more) · " ^ count (Candles.visible o)
      ^ " visible · " ^ count (Candles.drawn o) ^ " candles drawn"
      ^ (if Candles.group o > 1 then " (×" ^ string_of_int (Candles.group o) ^ " merged)" else "")
      ^ " · frame work " ^ ms (work c) ^ " ms")

(* ta: built-in studies run on the kernels, and a study of your own is a few
   kernel calls. *)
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
      String.concat " · " (List.map Indicator.name (Chart.indicators c))
      ^ " · recomputed per tick from the bar that changed · frame work " ^ ms (work c) ^ " ms")

(* engine Track: the live trades as dots by aggressor side, and the running
   buy minus sell volume, placed inside the bars that hold their times. *)
let section_tracks () =
  let buys = Track.create ~name:"Buy aggressor" ~overlay:true Track.Buys in
  let sells = Track.create ~name:"Sell aggressor" ~overlay:true Track.Sells in
  let cvd = Track.create ~name:"Cumulative volume delta" ~overlay:false Track.Line in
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
      count !trades ^ " live trades since load · delta " ^ Text.fixed 4 !delta ^ " BTC · frame work "
      ^ ms (work c) ^ " ms")

(* market Footprint: volume at each price inside the bar, split by side. *)
let section_footprint () =
  let c = candles ~visible_bars:8 ~interval:(Interval.Minutes 1) "footprint" in
  Chart.set_chart_style c Style.Footprint;
  stat "footprint" (fun () ->
      "Binance trades since load · candles where no trades arrived · frame work "
      ^ ms (work c) ^ " ms")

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
  stat "depth" (fun () -> string_of_int !count ^ " live snapshots since load · one dollar per row")

let section_example () =
  let b = Gen.bars 300 in
  let show id style visible_bars =
    let c = Chart.create_candles ~theme ~visible_bars ~name:"Made-up market" ~parent:(by_id id) b in
    Chart.set_trades c (Gen.synthetic_trades b);
    Chart.set_chart_style c style;
    c
  in
  Chart.set_book (show "example-book" Heatmap 110) (Gen.synthetic_book b);
  ignore (show "example-trades" Footprint 8)

(* engine Sessions: volume at price per day, with the value area and POC. *)
let section_sessions () =
  let c = candles ~interval:(Interval.Minutes 5) "sessions" in
  Chart.set_chart_style c Style.Svp;
  stat "sessions" (fun () ->
      count (Model.length (Chart.model c)) ^ " five-minute bars · one profile per UTC day · frame work "
      ^ ms (work c) ^ " ms")

(* web Spark: the smallest widget on the kit's plumbing (Surface, Frame,
   Lod), here the same closes in 160 x 32 px under the line chart. *)
let spark line =
  let row = Jsx.el "div" in
  Jsx.set row "className" (Jsx.str "stat");
  List.iter (fun (k, v) -> Jsx.style row k v)
    [ ("display", "flex"); ("alignItems", "center"); ("gap", "12px"); ("borderTop", "1px solid var(--border)") ];
  let box = Jsx.el "div" in
  List.iter (fun (k, v) -> Jsx.style box k v) [ ("width", "160px"); ("height", "32px"); ("flex", "none") ];
  let label = Jsx.el "span" in
  set_text label "Spark: the same closes as a sparkline, on the widget kit's Surface and Frame";
  Jsx.append_child row box;
  Jsx.append_child row label;
  let section = Jsx.get (by_id "lines") "parentNode" in
  Jsx.append_child section row;
  ignore (Spark.create ~theme ~parent:box line)

(* downsample Lod: a long line reduced to at most four vertices per pixel
   column (first, min, max, last), which draws the same as every point. *)
let section_lines () =
  (* A line chart needs its points up front: create it when they arrive. *)
  let chart = ref None in
  Binance.history ~symbol ~interval:(Interval.Minutes 1) ~before:infinity ~count:20_000 (fun b ->
      let line = Series.create () in
      for i = 0 to Bars.length b - 1 do Series.append line (Bars.time b i) (Bars.close b i) done;
      let c = Chart.create ~theme ~name:(symbol ^ " · closes") ~parent:(by_id "lines") line in
      Chart.fit c;
      chart := Some c;
      spark line);
  stat "lines" (fun () ->
      match !chart with
      | None -> "loading 20,000 one-minute closes (20 requests)…"
      | Some c ->
          let lod = Model.lod (Chart.model c) in
          count (Model.length (Chart.model c)) ^ " one-minute closes · " ^ count (Lod.visible lod)
          ^ " visible → " ^ count (Lod.length lod) ^ " vertices drawn"
          ^ (if Lod.reduced lod then " (M4)" else "")
          ^ " · frame work " ^ ms (work c) ^ " ms")

let () =
  Jsx.set (Jsx.get (Jsx.get Jsx.document "documentElement") "dataset") "theme" (Jsx.str theme.name);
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
       [| Jsx.fn0 (fun () -> List.iter (fun (el, f) -> set_text el (f ())) !stats); Jsx.int 500 |])
