open Pure

let quote () =
  Blind.ladder ~start:(fun () -> ref None) (fun previous _ quotes ->
    previous := Some quotes)
