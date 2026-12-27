(* A map of a market with no offers and, on request, one of no market at all,
   mounted for recording.cjs. *)
open Tradecaml_web

let () =
  let h = Hindsight.create () in
  let map = Ui.Fill_map.create ~horizon:10. h in
  for i = 0 to 9 do
    let bid = 10_000 + (i mod 3) in
    ignore (Hindsight.begin_event h : int);
    if i > 0 then Hindsight.resized h ~side:Buy ~price:(10_000 + (i - 1) mod 3) ~by:(-1);
    Hindsight.rested h ~side:Buy ~price:bid ~lots:1;
    Hindsight.resized h ~side:Buy ~price:bid ~by:1;
    Hindsight.touch h ~bid ~ask:max_int;
    Ui.Fill_map.append map ~time:(float i) ~bid ~ask:max_int
  done;
  let mount id map =
    let parent = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |] in
    ignore (Hindsight_view.create ~parent map : Hindsight_view.t)
  in
  mount "map" map;
  Jsx.set Jsx.global "mountEmpty"
    (Jsx.fn0 (fun () -> mount "empty" (Ui.Fill_map.create ~horizon:10. (Hindsight.create ()))))
