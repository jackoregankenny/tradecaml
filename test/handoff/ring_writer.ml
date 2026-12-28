open Handoff

let share t =
  let side = Ring.writer t in
  Cores.map ~cores:2 (fun () -> Ring.full side) [|(); ()|]
