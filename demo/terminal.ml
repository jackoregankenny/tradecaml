(* A small trading terminal. One simulated market fills a trade tape, a
   depth book, a watchlist and a chart feed, and every view reads those. *)

open Tradecaml
open Tradecaml_web
open Table
module D = Datatable

let element id = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |]
let text id s = Jsx.set (element id) "textContent" (Jsx.str s)

let theme =
  let query = Jsx.get (Jsx.get Jsx.window "location") "search" in
  let params = Jsx.new_ (Jsx.get Jsx.global "URLSearchParams") [| query |] in
  let name = Jsx.meth params "get" [| Jsx.str "theme" |] in
  if not (Jsx.is_nullish name) && String.equal (Jsx.to_string name) "light" then Theme.light else Theme.dark

let () = Jsx.set (Jsx.get (Jsx.get Jsx.document "documentElement") "dataset") "theme" (Jsx.str theme.name)

(* {1 The market}

   Prices are ticks and sizes lots. ALP trades every three simulated
   seconds, and each trade also moves one other symbol. *)

let rng = Gen.rng 708l
let random n = int_of_float (Gen.next rng *. float_of_int n)
let lots () = 1 + random 80
let ticks x = int_of_float (Float.round x)
let symbols = [| "ALP"; "BEX"; "CRN"; "DOV"; "ELM"; "FEN"; "GRT"; "HAY"; "IRX"; "JET"; "KST"; "LUX" |]
let opening = Array.mapi (fun i _ -> 10000. +. float_of_int (i * 331)) symbols
let prices = Array.copy opening
let clock = ref Gen.start_time

let bars = Bars.create ()
let history = Trades.create ()
let subscribers : Feed.live list ref = ref []
let delta = Track.create ~name:"Cumulative delta" ~overlay:false Line
let net = ref 0
let book = Depth.create ()
let volume = At_price.create ()
let watchlist = Source.log ~nums:3 ~texts:2 ()
let trades = Source.log ~nums:2 ~texts:2 ()

let () =
  Array.iteri (fun i symbol ->
      let row = Source.add_row watchlist in
      Source.set_text watchlist ~row ~field:0 (if i < 6 then "North" else "South");
      Source.set_text watchlist ~row ~field:1 symbol;
      Source.set_num watchlist ~row ~field:0 opening.(i);
      Source.set_num watchlist ~row ~field:1 0.;
      Source.set_num watchlist ~row ~field:2 0.) symbols

let number = Schema.Number { decimals = 0 }

let watch =
  D.create Schema.[| column ~width:9 "Book" Text (Str 0); column ~width:8 "Symbol" Text (Str 1);
                     column ~width:9 "Last" number (Num 0); column ~width:9 "Change" (Change { decimals = 0 }) (Num 1);
                     column ~width:10 "Lots" number (Num 2) |] watchlist

let tape =
  D.create ~order:Newest_first
    Schema.[| column ~width:11 "Time" Text (Str 0); column ~width:8 "Side" Text (Str 1);
              column ~width:11 "Price" number (Num 0); column ~width:10 "Size" number (Num 1) |] trades

let () =
  D.set_group watch [ 0 ];
  D.set_agg watch ~col:4 (Some Sum);
  D.set_agg watch ~col:3 (Some Mean)

let quote mid =
  Depth.clear book;
  for i = 0 to 39 do
    Depth.set book ~side:Bid ~price:(mid - i) ~size:(lots () + random 220);
    Depth.set book ~side:Ask ~price:(mid + 1 + i) ~size:(lots () + random 220)
  done

let update row qty =
  let next = Gen.tick rng ~last:prices.(row) ~vol:0.00012 in
  prices.(row) <- next;
  let last = Float.round next in
  D.set_num watch ~row ~col:2 (Float_u.of_float last);
  D.set_num watch ~row ~col:3 (Float_u.of_float (last -. opening.(row)));
  D.set_num watch ~row ~col:4 (Float_u.of_float (Source.num watchlist 2 row +. float_of_int qty))

let print ~buy ~price ~size =
  let two n = (if n < 10 then "0" else "") ^ string_of_int n in
  let s = int_of_float (Float.rem !clock 86400.) in
  let row = Source.add_row trades in
  Source.set_text trades ~row ~field:0 (two (s / 3600) ^ ":" ^ two (s / 60 mod 60) ^ ":" ^ two (s mod 60));
  Source.set_text trades ~row ~field:1 (if buy then "Buy" else "Sell");
  Source.set_num trades ~row ~field:0 (float_of_int price);
  Source.set_num trades ~row ~field:1 (float_of_int size);
  D.appended tape;
  At_price.add volume ~price ~size ~side:(if buy then Buy else Sell)

(* A buy lifts the ask and a sell hits the bid. *)
let trade ~recent =
  clock := !clock +. 3.;
  let time = !clock and buy = Gen.next rng > 0.5 and size = lots () in
  let mid = ticks prices.(0) in
  let price = if buy then mid + 1 else mid in
  let p = float_of_int price and v = float_of_int size in
  let start = Interval.bar_start (Minutes 1) time in
  if Bars.length bars = 0 || start > Bars.last_time bars then
    Bars.append bars ~time:start ~open_:p ~high:p ~low:p ~close:p ~volume:v
  else Bars.tick bars ~price:p ~volume:v;
  net := !net + if buy then size else -size;
  Track.add delta ~time (float_of_int !net);
  let side = if buy then Trades.Buy else Sell in
  if List.is_empty !subscribers then Trades.append history ~time ~price:p ~size:v ~side;
  List.iter (fun (l : Feed.live) -> l.trade_with_side ~side ~time ~price:p ~volume:v) !subscribers;
  if recent then print ~buy ~price ~size;
  update 0 size;
  update (1 + random 11) (lots ());
  let next = ticks prices.(0) in
  if next <> mid then quote next
  else Depth.set book ~side:(if buy then Ask else Bid) ~price ~size:(lots () + random 220)

let () =
  for i = 1 to 8012 do trade ~recent:(i > 7600) done

(* The charts see the market only as a feed: a page of history, then trades. *)
let feed : Feed.t =
  { symbols = [ { name = "ALP"; description = "Simulated" } ];
    history = (fun ~symbol:_ ~interval ~before ~count k ->
        let b = Interval.resample interval bars in
        let j = if before = infinity then Bars.length b else Bars.index_at_or_after b before in
        k (Feed.slice b (Int.max 0 (j - count)) j));
    subscribe = (fun ~symbol:_ ~interval:_ live ->
        subscribers := live :: !subscribers;
        fun () -> subscribers := List.filter (fun l -> l != live) !subscribers) }

(* {1 The views} *)

let chart ?visible_bars id name =
  let c = Chart.create_candles ~theme ?visible_bars ~name ~parent:(element id) (Bars.create ()) in
  Chart.connect c feed ~symbol:"ALP" ~interval:(Minutes 1);
  c

let price = chart ~visible_bars:110 "price" "ALP · 1m"
let footprint = chart ~visible_bars:7 "footprint" "ALP · 1m · Footprint"

let () =
  ignore (Chart.add_indicator price (Ema 21));
  ignore (Chart.add_indicator price (Ema 50));
  Chart.add_track price delta;
  Chart.set_trades footprint history;
  Chart.set_chart_style footprint Footprint

let ladder = Ladder.create ~traded:volume book

let () =
  let mid = ticks prices.(0) in
  Ladder.set_own ladder ~side:Bid ~price:(mid - 3) ~size:8;
  Ladder.set_own ladder ~side:Ask ~price:(mid + 5) ~size:12;
  Ladder.set_centre ladder (Follow { margin = 3 })

let hint = "Double-click price to centre"
let level = ref hint

let on_click side price =
  level := (match side with Depth.Bid -> "Bid " | Ask -> "Ask ") ^ string_of_int price ^ " selected"

let depth = Ladder_view.create ~theme ~parent:(element "depth") ~traded:true ~on_click ladder

let watch_view =
  let cell_colour (p : Paint.t) row col =
    if row < 0 || col <> 3 then p.text_strong
    else
      let v = Source.num watchlist 1 row in
      if v > 0. then p.up else if v < 0. then p.down else p.text
  in
  Table_view.create ~theme ~parent:(element "watch") ~totals:true ~flash:true ~cell_colour watch

let tape_view =
  let cell_colour (p : Paint.t) row col =
    if col = 0 then p.text
    else if col <> 1 || row < 0 then p.text_strong
    else if String.equal (Source.text trades 1 row) "Buy" then p.up
    else p.down
  in
  Table_view.create ~theme ~parent:(element "tape") ~follow:true ~cell_colour tape

(* {1 Commands} *)

let running = ref true
let keys = Keymap.create ~platform:Other ~timeout:1000. ()
let registry = Command.create ~keymap:keys ()

let () =
  let command name title chord f =
    Command.register registry (Command.make name ~title ~chords:[ Keymap.parse_exn chord ] (fun _ -> f ()))
  in
  command "centre" "Recentre depth" "F6" (fun () -> Ladder.recentre ladder; Ladder_view.changed depth);
  command "pause" "Pause or resume the feed" "F7" (fun () -> running := not !running);
  command "follow" "Follow the newest trade" "F8" (fun () -> Table_view.set_follow tape_view true);
  command "reset" "Reset the charts" "F9" (fun () -> Chart.reset price; Chart.reset footprint);
  let palette = Palette_view.create ~theme ~parent:(Jsx.get Jsx.document "body") registry in
  Jsx.listen (element "commands") "click" (fun _ -> Palette_view.show palette);
  Jsx.listen ~passive:false Jsx.document "keydown" (fun e ->
      match Keymap.key (Jsx.to_string (Jsx.get e "key")) with
      | None -> ()
      | Some chord ->
          match Keymap.feed keys ~scope:[] ~now:(Jsx.now ()) chord with
          | Fired name -> ignore (Jsx.meth e "preventDefault" [||]); ignore (Command.invoke registry name)
          | _ -> ())

(* {1 The loop} The readout is the mean interval between animation frames,
   including missed ones. *)

let () =
  let frame = Frame.create () and last = ref 0. and start = ref (-1.) and count = ref 0 in
  Frame.set_draw frame (fun ts _ ->
      if !running && ts -. !last >= 220. then begin
        last := ts;
        trade ~recent:true;
        Ladder_view.changed depth;
        Table_view.changed watch_view;
        Table_view.changed tape_view
      end;
      if !start < 0. then start := ts else incr count;
      if ts -. !start >= 500. then begin
        text "time" (Text.fixed 1 ((ts -. !start) /. float_of_int !count) ^ " ms / frame");
        text "level" !level;
        text "state" (if !running then "Running" else "Paused");
        start := ts;
        count := 0
      end;
      true);
  Frame.request frame
