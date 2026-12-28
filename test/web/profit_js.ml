open Tradecaml
open Tradecaml_web
module Curve = Profit.Curve
module View = Profit_view

let parent = Jsx.get Jsx.document "body"
let export name f = Jsx.set Jsx.global name (Jsx.fn0 f)
let curve = Curve.create ~parts:2
let broken = ref false
let format v = if !broken then failwith "format" else Text.number ~decimals:0 v
let view = View.create ~parent ~format ~names:[| "Trades"; "Holding" |] curve
let updates = ref 0
let report () =
  Jsx.set Jsx.global "firstRow" (Jsx.int (View.first view));
  Jsx.set Jsx.global "lastRow" (Jsx.int (View.last view));
  Jsx.set Jsx.global "updates" (Jsx.int !updates)

let rejects f = try f (); assert false with Invalid_argument _ -> ()
let add total =
  let i = Curve.length curve in
  Curve.record curve ~time:(float i) [| float (i * 3); total -. float (i * 3) |];
  View.changed view

let () =
  rejects (fun () -> ignore (View.create ~parent ~names:[| "Bad" |] curve));
  rejects (fun () -> View.select view ~first:0 ~last:0);
  rejects (fun () -> View.show view ~from:nan ~until:1.);
  rejects (fun () -> View.show view ~from:2. ~until:1.);
  View.set_on_select view (fun () -> incr updates; report ());
  export "report" report;
  export "single" (fun () -> add 0.);
  export "populate" (fun () ->
      List.iter add [10.; 5.; 2.; 7.; 12.; 6.; 9.; 11.; 13.; 16.];
      rejects (fun () -> View.select view ~first:2 ~last:1);
      rejects (fun () -> View.select view ~first:0 ~last:11));
  export "selectRows" (fun () -> View.select view ~first:2 ~last:4);
  export "append" (fun () -> add 18.; add 20.);
  export "recent" (fun () -> View.show view ~from:8. ~until:12.);
  export "earlier" (fun () -> View.show view ~from:2. ~until:5.);
  export "clear" (fun () -> View.clear view);
  export "all" (fun () -> View.show_all view);
  export "toggleFormat" (fun () -> broken := not !broken);
  export "light" (fun () -> View.set_theme view Theme.light);
  export "destroy" (fun () -> View.destroy view);
  export "dense" (fun () ->
      let curve = Curve.create ~parts:1 and row = [| -10. |] in
      let view = View.create ~parent curve in
      let record () = Curve.record curve ~time:50.25 row in
      for _ = 1 to 100 do record () done;
      View.changed view;
      export "dropOne" (fun () ->
          for i = 100 to 999_999 do
            row.(0) <- (if i = 500_001 then -1000. else -10.);
            record ()
          done;
          View.changed view;
          View.show view ~from:50.25 ~until:50.25;
          assert (View.first view = 0 && View.last view = 999_999));
      export "destroyDense" (fun () -> View.destroy view))
