open Tradecaml
open Tradecaml_web
module Market = Profit_market

let element id = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |]
let text id s = Jsx.set (element id) "textContent" (Jsx.str s)
let click id f = Jsx.listen (element id) "click" (fun _ -> f ())

let theme =
  let query = Jsx.get (Jsx.get Jsx.window "location") "search" in
  let params = Jsx.new_ (Jsx.get Jsx.global "URLSearchParams") [| query |] in
  let name = Jsx.meth params "get" [| Jsx.str "theme" |] in
  if not (Jsx.is_nullish name) && Jsx.to_string name = "light" then Theme.light else Theme.dark

let mount ~theme ~parent =
  let curve = Tradecaml.Profit.Curve.create ~parts:4 in
  let names = [| "At the trade"; "First 5 seconds"; "Holding"; "Fees" |] in
  let view = Profit_view.create ~theme ~names ~parent curve in
  curve, view

let () =
  Jsx.set (Jsx.get (Jsx.get Jsx.document "documentElement") "dataset") "theme" (Jsx.str theme.name);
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
