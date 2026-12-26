(* A map of a market with no offers, mounted for recording.cjs. *)
open Tradecaml_web

let () =
  let h = Hindsight.create () in
  let map = Ui.Fill_map.create ~horizon:10. h in
  for i = 0 to 9 do
    let bid = 10_000 + (i mod 3) in
    ignore (Hindsight.begin_event h : int);
    Hindsight.touch h ~bid ~ask:max_int;
    Ui.Fill_map.append map ~time:(float i) ~bid ~ask:max_int
  done;
  let parent = Jsx.meth Jsx.document "getElementById" [| Jsx.str "map" |] in
  ignore (Hindsight_view.create ~parent map : Hindsight_view.t)
