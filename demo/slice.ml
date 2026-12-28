open Tradecaml
open Tradecaml_web
module Market = Slice_market
module Charts = Tradecaml.Slice.Charts
module Luck = Tradecaml.Slice.Luck

let element id = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |]
let text id s = Jsx.set (element id) "textContent" (Jsx.str s)
let click id f = Jsx.listen (element id) "click" (fun _ -> f ())
let disable id on = Jsx.set (element id) "disabled" (Jsx.bool on)
let count n = Text.group (string_of_int n)
let average (g : Charts.group) =
  if g.#rows = 0 then "—"
  else
    let x = Float_u.to_float g.#mean in
    (if x >= 0.005 then "+" else "") ^ Text.fixed 2 x

let theme =
  let query = Jsx.get (Jsx.get Jsx.window "location") "search" in
  let params = Jsx.new_ (Jsx.get Jsx.global "URLSearchParams") [| query |] in
  let name = Jsx.meth params "get" [| Jsx.str "theme" |] in
  if not (Jsx.is_nullish name) && Jsx.to_string name = "light" then Theme.light else Theme.dark

(* Run [f] when the page has nothing better to do, for as many milliseconds
   as the browser says it can spare: up to 50 if nobody is touching the page.
   Without requestIdleCallback, take part of a frame. Only one job may be
   pending. Each turn reads the current selection. *)
let idle f =
  if Jsx.is_nullish (Jsx.get Jsx.window "requestIdleCallback") then begin
    let frame = Frame.create () in
    Frame.set_draw frame (fun _ _ -> f 4.; false);
    Frame.request frame
  end else
    ignore (Jsx.meth Jsx.window "requestIdleCallback"
              [| Jsx.fn1 (fun spare -> f (Float.max 4. (Jsx.to_float (Jsx.meth spare "timeRemaining" [||])))); Jsx.obj [| "timeout", Jsx.int 100 |] |])

let rounds = 199

type run = {
  charts : Charts.t;
  luck : Luck.t;
  view : Slice_view.t;
  mutable ready : bool;
  mutable queued : bool;
}

let selected charts =
  let rec any chart = chart >= 0 && (Charts.first charts ~chart >= 0 || any (chart - 1)) in
  any (Charts.charts charts - 1)

let rec report run =
  let charts = run.charts and luck = run.luck in
  let show result why = text "luck" result; text "explain" why in
  if not (selected charts) then show "Pick a range" "We’ll look for equally big gains or losses."
  else if not run.ready then show "Still loading…" "Counting starts when all trades are in."
  else if (Charts.kept charts).#rows < 30 then show "Keep 30 or more" "Too few trades to tell."
  else if Luck.rounds luck < rounds then begin
    show "Still counting…" (string_of_int (Luck.rounds luck) ^ " of 199 rounds done");
    if not run.queued then begin
      run.queued <- true;
      idle (fun spare ->
          run.queued <- false;
          if run.ready then begin
            let until = Jsx.now () +. spare in
            if selected charts && (Charts.kept charts).#rows >= 30 then
              while Luck.rounds luck < rounds && Jsx.now () < until do
                Luck.run luck ~rows:4000
              done;
            report run
          end)
    end
  end else begin
    let chance = Float_u.to_float (Luck.chance luck) in
    let n = 1. /. chance in
    let label =
      if chance > 0.95 then "About every time"
      else if n > 199.5 then "Never in 199 tries"
      else "About 1 time in " ^ Text.fixed (if n < 2. then 1 else 0) n
    in
    let why =
      if chance <= 0.05 then "Luck rarely finds a gap this big."
      else if chance >= 0.2 then "Luck often finds a gap this big."
      else "Luck sometimes finds a gap this big."
    in
    show label why
  end

let update run =
  let kept = Charts.kept run.charts and all = Charts.all run.charts in
  text "kept" (count kept.#rows);
  text "all" (count all.#rows);
  text "average" (average kept);
  text "baseline" (average all);
  let mean = Float_u.to_float kept.#mean in
  let colour = if mean < -0.005 then "down" else if mean >= 0.005 then "up" else "" in
  Jsx.set (element "average") "className" (Jsx.str colour);
  disable "reset" (not (selected run.charts));
  report run

let mount charts =
  let view = Slice_view.create ~theme charts in
  Array.iteri (fun chart (id, title, axis) ->
      Slice_view.mount view ~parent:(element id) ~title ~chart axis) Market.axes;
  let run = { charts; view; luck = Luck.create charts; ready = false; queued = false } in
  Slice_view.set_on_select view (fun () -> update run);
  run

let clear charts =
  for chart = 0 to Charts.charts charts - 1 do
    if Charts.first charts ~chart >= 0 then Charts.clear charts ~chart
  done

let changed run =
  Slice_view.changed run.view;
  update run

let load run ~scrambled batch =
  let frame = Frame.create () in
  disable "scramble" true;
  Jsx.set (element "challenge") "hidden" (Jsx.bool (not scrambled));
  text "scramble" (if scrambled then "Restore the results" else "Scramble the results");
  Frame.set_draw frame (fun _ _ ->
      run.ready <- batch ();
      if run.ready then begin
        disable "scramble" false;
        text "progress" (if scrambled then "Results scrambled" else string_of_int Market.days ^ " simulated days")
      end;
      changed run;
      not run.ready);
  Frame.request frame

let () =
  Jsx.set (Jsx.get (Jsx.get Jsx.document "documentElement") "dataset") "theme" (Jsx.str theme.name);
  let original = Market.create () and generate = Market.generate () in
  let active = ref (mount original) and scrambled = ref false and days = ref [] in
  let choose chart first last =
    let run = !active in
    clear run.charts;
    if chart >= 0 then Charts.select run.charts ~chart ~first ~last;
    changed run
  in
  click "thin" (fun () -> choose 2 0 2);
  click "narrow" (fun () -> choose 1 0 0);
  click "late" (fun () -> choose 0 10 10);
  click "reset" (fun () -> choose (-1) 0 0);
  click "scramble" (fun () ->
      !active.ready <- false;
      Slice_view.destroy !active.view;
      scrambled := not !scrambled;
      clear original;
      let charts = if !scrambled then Market.create () else original in
      active := mount charts;
      load !active ~scrambled:!scrambled (fun () ->
          let first = Charts.length charts and n = Charts.length original in
          if !scrambled then begin
            let trades = Array.concat (List.rev !days) in
            text "progress" "Scrambling…";
            for i = first to Int.min (first + 5000) n - 1 do
              Market.add charts (Market.scrambled trades i)
            done
          end;
          Charts.length charts = n));
  load !active ~scrambled:false (fun () ->
      let trades = generate () in
      Array.iter (Market.add original) trades;
      days := trades :: !days;
      let day = List.length !days in
      text "progress" ("Simulating day " ^ string_of_int day ^ " of " ^ string_of_int Market.days ^ "…");
      day = Market.days)
