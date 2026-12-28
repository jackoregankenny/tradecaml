open Handoff

let share t =
  let side = Latest.reader t in
  Cores.map ~cores:2 (fun () -> Latest.next side) [|(); ()|]
