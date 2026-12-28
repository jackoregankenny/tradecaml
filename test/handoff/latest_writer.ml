open Handoff

let share t =
  let side = Latest.writer t in
  Cores.map ~cores:2 (fun () -> Latest.publish side 0) [|(); ()|]
