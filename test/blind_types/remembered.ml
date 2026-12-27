open Pure

let total = ref 0

let quote () =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    total := !total + Blind.Past.seen past;
    #(!total, Blind.no_ask))
