open Tradecaml
open Tradecaml_web
module Charts = Slice.Charts
module View = Slice_view

let charts = Charts.create ~bins:[| 5; 2 |]
let view = View.create charts
let parent = Jsx.get Jsx.document "body"
let export name f = Jsx.set Jsx.global name (Jsx.fn0 f)
let selections = ref 0

let () =
  let axis = Slice.Axis.names [| "A"; "B"; "C"; "D"; "E" |] in
  (try View.mount view ~parent ~title:"Bad" ~chart:1 axis; assert false with Invalid_argument _ -> ());
  View.mount view ~parent ~title:"Stock" ~chart:0 axis;
  View.mount view ~parent ~title:"Side" ~chart:1 (Slice.Axis.names [| "Buy"; "Sell" |]);
  View.set_on_select view (fun () ->
      incr selections;
      Jsx.set Jsx.global "updates" (Jsx.int !selections);
      Jsx.set Jsx.global "kept" (Jsx.int (Charts.kept charts).#rows));
  export "populate" (fun () ->
      Array.iteri (fun i n ->
          Charts.add charts ~outcome:(n -. 1.) [| i; 0 |];
          Charts.add charts ~outcome:(n +. 1.) [| i; 1 |])
        [| 10.; 2.; -1.; -2. |];
      View.changed view; View.changed view);
  export "choose" (fun () -> Charts.select charts ~chart:0 ~first:2 ~last:3; View.changed view);
  export "total" (fun () -> View.set_measure view Total);
  export "light" (fun () -> View.set_theme view Theme.light);
  export "destroy" (fun () -> View.destroy view)
