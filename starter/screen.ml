open Tradecaml
open Tradecaml_web

let element id = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |]

let prices = Series.create ()
let time () = Series.last_x prices
let mid () = Series.last_y prices
let random = Gen.rng 42l
let next_price () = if Gen.next random < 0.5 then mid () -. 1. else mid () +. 1.

let () =
  Series.append prices Gen.start_time 1000.;
  for _ = 1 to 120 do
    Series.append prices (time () +. 1.) (next_price ())
  done

let chart = Chart.create ~parent:(element "chart") ~name:"ALP" prices
let () = Chart.set_time_range chart ~from:(time () -. 60.) ~until:(time ())

let text id value = Jsx.set (element id) "textContent" (Jsx.str value)

let book = Depth.create ()
let ladder = Ladder.create book
let depth = Ladder_view.create ~parent:(element "ladder") ladder
let sizes = Gen.rng 7l
let shares () = 10 + int_of_float (Gen.next sizes *. 90.)

let quote () =
  let centre = int_of_float (mid ()) in
  Depth.clear book;
  for i = 1 to 20 do
    Depth.set book ~side:Bid ~price:(centre - i) ~size:(shares ());
    Depth.set book ~side:Ask ~price:(centre + i) ~size:(shares ())
  done;
  Ladder_view.changed depth;
  text "buy" ("Buy at " ^ string_of_int (Depth.best_ask book));
  text "sell" ("Sell at " ^ string_of_int (Depth.best_bid book))

let () = Ladder.set_centre ladder (Follow { margin = 4 })

open Profit

let ledger = Ledger.create ~after:5. ~worth:[| 1. |]
let curve = Curve.create ~parts:4
let parts = Array.make 4 0.
let names = [| "At the trade"; "First 5 seconds"; "Holding"; "Fees" |]
let profit = Profit_view.create ~parent:(element "profit") ~names curve

let record () =
  Ledger.read ledger parts;
  Curve.record curve ~time:(time ()) parts;
  Profit_view.changed profit

let () =
  let step () =
    Chart.append chart (time () +. 1.) (next_price ());
    quote ();
    Ledger.price ledger ~time:(time ()) ~stock:0 (mid ());
    record ();
    text "mid" (Text.fixed 0 (mid ()))
  in
  step ();
  ignore (Jsx.meth Jsx.window "setInterval" [| Jsx.fn0 step; Jsx.num 1000. |])

let trade lots price =
  Ledger.trade ledger ~time:(time ()) ~stock:0 ~lots ~price:(float_of_int price) ~fee:0.;
  record ();
  let position = Float_u.to_float (Ledger.position ledger ~stock:0) in
  text "position" (Text.fixed 0 position)

let () =
  Jsx.listen (element "buy") "click" (fun _ -> trade 1. (Depth.best_ask book));
  Jsx.listen (element "sell") "click" (fun _ -> trade (-1.) (Depth.best_bid book))
