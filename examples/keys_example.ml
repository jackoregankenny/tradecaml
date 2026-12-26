(* A command can be found by title or fired from the keyboard. *)
open Tradecaml

let () =
  let km = Keymap.create ~platform:Mac ~timeout:1000. () in
  let palette = Command.create ~keymap:km () in
  let opened = ref false in
  Command.register palette
    (Command.make "chart" ~title:"Open chart" ~chords:[ Keymap.parse_exn "Mod-k c" ]
       (fun _ -> opened := true));
  Command.register palette (Command.make "close" ~title:"Close pane" ignore);
  let hits = Command.search palette "open ch" in
  assert (Array.length hits = 1 && String.equal hits.(0).command.name "chart");
  let press now key = Keymap.feed km ~scope:[] ~now (Option.get key) in
  let first = press 0. (Keymap.key ~meta:true "k") in
  assert (first = Pending && not !opened);
  match press 250. (Keymap.key "c") with
  | Fired name ->
      let result = Command.invoke palette name in
      assert (Result.is_ok result && !opened)
  | Pending | Unbound -> assert false
