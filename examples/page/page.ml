(* A chart, a depth ladder, a live table and a command bar on one page. *)

open Tradecaml
open Tradecaml_web

let place id = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |]

(* The chart: 5,000 made-up bars, then live trades. *)
let bars = Gen.bars 5_000
let chart = Chart.create_candles ~parent:(place "chart") ~name:"TEST" bars
let average = Chart.add_indicator chart (Sma 20)
let trade price = Chart.tick chart ~price ~volume:5.

(* The ladder: buyers on the left, sellers on the right. *)
let book = Depth.create ()

let () =
  for i = 0 to 9 do
    Depth.set book ~side:Bid ~price:(100 - i) ~size:(20 + (7 * i));
    Depth.set book ~side:Ask ~price:(101 + i) ~size:(25 + (5 * i))
  done

let ladder = Ladder.create book
let ladder_view = Ladder_view.create ~parent:(place "ladder") ladder

let quote side price size =
  Depth.set book ~side ~price ~size;
  Ladder_view.changed ladder_view

(* The table: one row per symbol, biggest move first. *)
open Table

let rows = Source.log ~nums:2 ~texts:1 ()

let table =
  Datatable.create
    Schema.[| column ~width:10 "Symbol" Text (Str 0);
              column ~width:10 "Last" (Number { decimals = 2 }) (Num 0);
              column ~width:10 "Change" (Change { decimals = 2 }) (Num 1) |]
    rows

let () =
  List.iter (fun (symbol, last, change) ->
      let row = Source.add_row rows in
      Source.set_text rows ~row ~field:0 symbol;
      Source.set_num rows ~row ~field:0 last;
      Source.set_num rows ~row ~field:1 change;
      Datatable.appended table)
    [ ("ALP", 101.25, 0.5); ("BEX", 48.1, -1.2); ("CRN", 312.0, 4.75) ];
  Datatable.set_sort table [ (2, Desc) ]

let table_view = Table_view.create ~parent:(place "table") ~flash:true table

let last_price row price =
  Datatable.set_num table ~row ~col:1 (Float_u.of_float price);
  Table_view.changed table_view

(* The command bar: press Cmd-K or Ctrl-K. *)
let commands = Command.create ()

let () =
  let command name title run = Command.register commands (Command.make name ~title (fun _ -> run ())) in
  command "fit" "Show every bar" (fun () -> Chart.fit chart);
  command "average" "Remove the moving average" (fun () -> Chart.remove_indicator chart average);
  command "centre" "Centre the ladder" (fun () -> Ladder.recentre ladder; Ladder_view.changed ladder_view)

let palette = Palette_view.create ~parent:(Jsx.get Jsx.document "body") commands

(* Something to watch. Your own feed calls the same three functions. *)
let () =
  let random = Gen.rng 1l in
  let step () =
    let price = Bars.last_close bars *. (0.9995 +. (0.001 *. Gen.next random)) in
    trade price;
    last_price 0 price;
    quote Bid (91 + int_of_float (10. *. Gen.next random)) (1 + int_of_float (90. *. Gen.next random))
  in
  ignore (Jsx.meth Jsx.window "setInterval" [| Jsx.fn0 step; Jsx.num 200. |])
