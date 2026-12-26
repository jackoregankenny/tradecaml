open Tradecaml
open Tradecaml_web
open Table
module M = Ui.Fill_map

let element id = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |]
let text id s = Jsx.set (element id) "textContent" (Jsx.str s)
let click id f = Jsx.listen (element id) "click" (fun _ -> f ())
let pressed id on =
  ignore (Jsx.meth (element id) "setAttribute" [| Jsx.str "aria-pressed"; Jsx.str (string_of_bool on) |])

let theme =
  let query = Jsx.get (Jsx.get Jsx.window "location") "search" in
  let params = Jsx.new_ (Jsx.get Jsx.global "URLSearchParams") [| query |] in
  let name = Jsx.meth params "get" [| Jsx.str "theme" |] in
  if not (Jsx.is_nullish name) && String.equal (Jsx.to_string name) "light" then Theme.light else Theme.dark

let () = Jsx.set (Jsx.get (Jsx.get Jsx.document "documentElement") "dataset") "theme" (Jsx.str theme.name)

let market = Hindsight_market.create ()
let map = market.map
let format p = Text.fixed 2 (float p /. 100.)
let latest () = M.time map (M.length map - 1)

(* Leave enough recorded time for both patience and the markout horizon,
   even for the last placement in the sample. *)
let patience = 30.
let table id side =
  let src = Source.log ~nums:4 ~texts:0 () in
  let dst = Array.init 6 (fun d ->
      let row = Source.add_row src in
      Source.set_num src ~row ~field:0 (float d);
      M.stats ()) in
  let number decimals = Schema.Number { decimals } in
  let data = Datatable.create Schema.[|
      column ~width:10 "Ticks back" (number 0) (Num 0);
      column ~width:9 "Fill %" (number 1) (Num 1);
      column ~width:10 "Wait (s)" (number 2) (Num 2);
      column ~width:14 "Move (ticks)" (Change { decimals = 2 }) (Num 3) |] src in
  let cell_colour (p : Paint.t) row col =
    if col <> 3 || row < 0 then p.text_strong else
    let x = Source.num src 3 row in
    if x > 0. then p.up else if x < 0. then p.down else p.text
  in
  let table = Table_view.create ~theme ~parent:(element id) ~cell_colour data in
  fun start stop ->
    M.by_distance map ~start ~stop ~patience ~side ~dst;
    Array.iteri (fun row s ->
        let set col x = Datatable.set_num data ~row ~col (Float_u.of_float x) in
        set 1 (100. *. M.share s);
        set 2 (M.mean_wait s);
        set 3 (M.mean_markout s)) dst;
    Table_view.changed table

let clock time =
  let s = int_of_float time in
  Text.pad2 (s / 3600 mod 24) ^ ":" ^ Text.pad2 (s / 60 mod 60) ^ ":" ^ Text.pad2 (s mod 60)

let mount () =
  let view = Hindsight_view.create ~theme ~parent:(element "map") ~format map in
  let buys = table "buys" Buy and sells = table "sells" Sell in
  let update_tables () =
    let stop = latest () -. patience -. M.horizon map in
    let start = stop -. 120. in
    buys start stop;
    sells start stop;
    text "sample" (clock start ^ " – " ^ clock stop)
  in
  let refresh () =
    text "clock" (clock (latest ()));
    Hindsight_view.changed view
  in
  let running = ref true and frame = Frame.create () and last = ref (-1.) and summary = ref 0. in
  let horizons = [1; 10; 60] in
  let button n = "h" ^ string_of_int n in
  List.iter (fun n -> click (button n) (fun () ->
      M.set_horizon map (float n);
      List.iter (fun k -> pressed (button k) (k = n)) horizons;
      refresh ();
      update_tables ())) horizons;
  let mode outcome =
    pressed "outcome" outcome;
    pressed "wait" (not outcome);
    Jsx.set (element "moves") "hidden" (Jsx.bool (not outcome));
    Jsx.set (element "waits") "hidden" (Jsx.bool outcome);
    Hindsight_view.set_mode view (if outcome then Outcome else Wait)
  in
  click "outcome" (fun () -> mode true);
  click "wait" (fun () -> mode false);
  click "pause" (fun () ->
      running := not !running;
      text "pause" (if !running then "Pause" else "Resume");
      last := -1.;
      if !running then Frame.request frame else update_tables ());
  Jsx.set (element "controls") "disabled" (Jsx.bool false);
  Jsx.set (element "pause") "disabled" (Jsx.bool false);
  refresh ();
  update_tables ();
  Frame.set_draw frame (fun ms _ ->
      if !last < 0. then last := ms;
      if !running && ms -. !last >= 250. then begin
        let count = Int.min 64 (int_of_float ((ms -. !last) *. 0.064)) in
        Hindsight_market.run market count;
        last := Float.max (ms -. 16.) (!last +. float count /. 0.064);
        refresh ();
        if ms -. !summary >= 3000. then (summary := ms; update_tables ())
      end;
      !running);
  Frame.request frame

(* Give the browser a paint and input opportunity between batches.
   The map and tables mount together once the full sample is available. *)
let () =
  let preload = Frame.create () and total = 30 * 60 * 64 in
  Frame.set_draw preload (fun _ _ ->
      let deadline = Jsx.now () +. 12. in
      Hindsight_market.run market 1920;
      while M.length map < total && Jsx.now () < deadline do
        Hindsight_market.run market 1920
      done;
      if M.length map < total then begin
        text "clock" ("Loading " ^ string_of_int (M.length map * 100 / total) ^ "%");
        true
      end else (mount (); false));
  Frame.request preload
