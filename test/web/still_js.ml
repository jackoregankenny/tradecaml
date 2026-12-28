open Tradecaml
open Tradecaml_web
module View = Still_view

let parent = Jsx.get Jsx.document "body"
let export name f = Jsx.set Jsx.global name (Jsx.fn0 f)
let theme = ref Theme.dark
let broken = ref "" and long = ref false
let write name s =
  if String.equal !broken name then failwith name;
  if !long then String.make 200 'x' else s

let mount ?(offset = 0.) ?(rows = 275) ?(dates = false) ?past unit =
  let past = match past with
    | Some a -> a
    | None -> Float.Array.init rows (fun i -> float (i mod 11 - 4) +. offset) in
  let history = Still.create past in
  let format v = write "format" (Text.number ~decimals:2 v) in
  let label = if dates then Some (fun i -> write "label" ("May " ^ string_of_int (i + 1))) else None in
  let view = View.create ~parent ~theme:!theme ~format ~unit ?label history in
  let add n shift =
    for _ = 1 to n do Still.add history (float (Still.length history mod 11 - 4) +. shift) done;
    View.changed view
  in
  export "answers" (fun () ->
      let n = Still.length history in
      let g = Still.gap history in
      let answer name v = Jsx.set Jsx.global name v in
      let amount v = Jsx.str (Text.number ~decimals:2 (Float.abs (Float_u.to_float v))) in
      answer "low" (amount g.#low); answer "high" (amount g.#high);
      answer "guess" (Jsx.int ((Still.change history).#from + 1));
      let i = ref 0 in
      while !i < n && Float_u.to_float (Still.chance_at history !i) > 0.05 do incr i done;
      answer "alarmDay" (Jsx.int (!i + 1));
      answer "firstOdds" (Jsx.str (Text.fixed 0 (Float.floor (1. /. Float_u.to_float (Still.chance_at history 0))))));
  Jsx.set Jsx.global "live" (Jsx.fn1 (fun a ->
      for i = 0 to Jsx.to_int (Jsx.get a "length") - 1 do Still.add history (Jsx.fl a (string_of_int i)) done;
      View.changed view));
  export "rise" (fun () -> for i = 1 to 15 do Still.add history (float i +. 10.) done; View.changed view);
  export "fall" (fun () -> for i = 1 to 15 do Still.add history (-.float i -. 10.) done; View.changed view);
  export "one" (fun () -> add 1 0.);
  export "five" (fun () -> add 4 0.);
  export "unchanged" (fun () -> add 110 0.);
  export "late" (fun () -> add 20 (-6.));
  export "spike" (fun () -> add 25001 0.; add 1 (-1e6); add 1 1e6; add 25000 0.);
  export "worse" (fun () -> add 110 (-4.));
  export "better" (fun () -> add 110 4.);
  export "shock" (fun () -> add 1 (-1e100); add 20 0.);
  export "thousand" (fun () -> add (1000 - Still.length history) 0.);
  export "many" (fun () -> add (100_000 - Still.length history) 0.);
  export "million" (fun () -> add (1_000_000 - Still.length history) 0.);
  export "redraw" (fun () -> View.changed view);
  export "light" (fun () -> theme := Theme.light; View.set_theme view !theme);
  export "destroy" (fun () -> View.destroy view)

let () =
  export "shortPast" (fun () -> mount ~rows:5 "day");
  export "zeros" (fun () -> mount ~past:(Float.Array.make 1000 0.) "day");
  export "threeZeros" (fun () -> mount ~past:(Float.Array.make 3 0.) "day");
  export "ones" (fun () -> mount ~past:(Float.Array.make 1000 1.) "day");
  export "noProfit" (fun () -> mount ~offset:(-2.) "day");
  export "mountDay" (fun () -> mount "day");
  export "mountHour" (fun () -> mount "hour");
  export "mountDates" (fun () -> mount ~dates:true "day");
  export "longWords" (fun () -> long := true; mount ~dates:true (String.make 200 'x'));
  List.iter (fun k -> export ("break_" ^ k) (fun () -> broken := k)) ["format"; "label"; ""];
  mount "day"
