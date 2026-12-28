open Tradecaml
open Tradecaml_web

let element id = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |]
let text id s = Jsx.set (element id) "textContent" (Jsx.str s)
let click id f = Jsx.listen (element id) "click" (fun _ -> f ())

let theme =
  let query = Jsx.get (Jsx.get Jsx.window "location") "search" in
  let params = Jsx.new_ (Jsx.get Jsx.global "URLSearchParams") [| query |] in
  let name = Jsx.meth params "get" [| Jsx.str "theme" |] in
  if not (Jsx.is_nullish name) && Jsx.to_string name = "light" then Theme.light else Theme.dark

let chart () =
  let parent = element "still" in
  let frame = Frame.create () and playing = ref false and next = ref 0. in
  let current = ref None in
  let play on =
    playing := on;
    text "live" (if on then "Pause" else "Play");
    if on then Frame.request frame
  in
  let start finished =
    Option.iter (fun (_, view, _) -> Still_view.destroy view) !current;
    let value id = Jsx.to_string (Jsx.get (element id) "value") in
    let loss = match value "loss" with "none" -> 0. | "half" -> 0.45 | "negative" -> 1.35 | _ -> 0.9 in
    let after = match value "when" with "first" -> 0 | "later" -> 300 | _ -> 100 in
    Jsx.set (element "when") "disabled" (Jsx.bool (loss = 0.));
    let history, add = Still_market.strategy () and alarm = ref 0 in
    let view = Still_view.create ~theme ~parent history in
    let limit = Int.max 250 (after + 150) in
    let advance rows =
      for _ = 1 to rows do
        add ~after ~loss;
        if !alarm = 0 && Float_u.to_float (Still.chance history) <= 0.05 then alarm := Still.length history
      done;
      Still_view.changed view;
      let day = Still.length history in
      let truth = if loss = 0. then "No change" else "Actual change on day " ^ string_of_int (after + 1) in
      let signal = if !alarm = 0 then "No alarm" else "Alarm on day " ^ string_of_int !alarm in
      text "rows" ("Day " ^ string_of_int day ^ "  ·  " ^ truth ^ "  ·  " ^ signal);
      if day = limit then play false
    in
    current := Some (history, view, limit);
    next := 0.;
    Frame.set_draw frame (fun now _ ->
        if !playing && now >= !next then (advance 1; next := now +. 45.);
        !playing);
    advance (if finished then limit else 0);
    play (not finished)
  in
  click "live" (fun () ->
      match !current with
      | Some (t, _, n) when Still.length t = n -> start false
      | _ -> play (not !playing));
  click "reset" (fun () -> start false);
  List.iter (fun id -> Jsx.listen (element id) "change" (fun _ -> start false)) ["loss"; "when"];
  start true

let grid id =
  let parent = element id and count = ref 0 in
  let cells = Array.init 100 (fun _ ->
      let el = Jsx.el "span" in Jsx.append_child parent el; el) in
  let report () = text (id ^ "-count") (string_of_int !count ^ " of 100 false alarms") in
  let clear () =
    Array.iter (fun cell -> Jsx.set cell "className" (Jsx.str "")) cells;
    count := 0; report ()
  in
  let mark i =
    if String.equal (Jsx.to_string (Jsx.get cells.(i) "className")) "" then begin
      Jsx.set cells.(i) "className" (Jsx.str "alarm");
      incr count; report ()
    end
  in
  clear (); clear, mark

let compare_checks () =
  let reset_a, a = grid "ordinary" and reset_b, b = grid "daily" in
  let frame = Frame.create () in
  let run () =
    let rng = Gen.rng 1l and trials = Array.make 100 None in
    let day = ref 0 and index = ref 0 and next = ref 0. in
    reset_a (); reset_b ();
    Jsx.set (element "run") "disabled" (Jsx.bool true);
    Frame.set_draw frame (fun now _ ->
        if now >= !next then begin
          let stop = Jsx.now () +. 4. in
          while !index < 100 && Jsx.now () < stop do
            let i = !index in
            (match trials.(i) with
             | None -> trials.(i) <- Some (Still_market.trial rng)
             | Some t ->
                 let ordinary, still = Still_market.check rng t in
                 if ordinary then a i;
                 if still then b i);
            incr index
          done;
          if !index = 100 then begin
            text "day" ("Day " ^ string_of_int !day ^ " of 250");
            index := 0; incr day; next := now +. 38.
          end
        end;
        if !day <= 250 then true else begin
          Jsx.set (element "run") "disabled" (Jsx.bool false);
          text "run" "Run again"; false
        end);
    Frame.request frame
  in
  click "run" run;
  (* Play it once when it first comes into view. *)
  let observer = Jsx.get Jsx.global "IntersectionObserver" and pending = ref true in
  if not (Jsx.is_nullish observer) then begin
    let seen entries =
      if !pending && Jsx.to_bool (Jsx.get (Jsx.get entries "0") "isIntersecting") then (pending := false; run ())
    in
    ignore (Jsx.meth (Jsx.new_ observer [| Jsx.fn1 seen |]) "observe" [| element "ordinary" |])
  end

let () =
  Jsx.set (Jsx.get (Jsx.get Jsx.document "documentElement") "dataset") "theme" (Jsx.str theme.name);
  chart (); compare_checks ()
