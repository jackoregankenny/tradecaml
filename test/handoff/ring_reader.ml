open Handoff

let share t =
  let side = Ring.reader t in
  Cores.map ~cores:2 (fun () -> Ring.next side) [|(); ()|]
