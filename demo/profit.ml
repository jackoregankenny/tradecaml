open Tradecaml
open Tradecaml_web
open Demo_page
module Market = Profit_market

let mount ~theme ~parent =
  let curve = Tradecaml.Profit.Curve.create ~parts:4 in
  let names = [| "At the trade"; "First 5 seconds"; "Holding"; "Fees" |] in
  let view = Profit_view.create ~theme ~names ~parent curve in
  curve, view

let () =
  let parent = element "profit" in
  let curve, view = mount ~theme ~parent in
  let record = Market.create curve in
  let append rows =
    record rows;
    Profit_view.changed view;
    text "rows" (Text.group (string_of_int (Tradecaml.Profit.Curve.length curve)) ^ " prices")
  in
  append (Market.days * Market.session);
  click "reset" (fun () -> Profit_view.clear view; Profit_view.show_all view);
  let frame = Frame.create () and live = ref false and next = ref 0. in
  Frame.set_draw frame (fun now _ ->
      if !live && now >= !next then (append 60; next := now +. 200.);
      !live);
  click "live" (fun () ->
      live := not !live;
      text "live" (if !live then "Pause" else "Go live");
      if !live then Frame.request frame)
