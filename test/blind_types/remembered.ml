open Pure

let total = ref 0

let quote () =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    total := !total + Blind.Past.seen past;
    #{ bid = !total; bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
