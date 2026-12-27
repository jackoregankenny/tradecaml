open Pure

let quote (price : (int -> int) @ stateless) =
  Blind.strategy ~start:(fun () -> ref 0) (fun total past ->
    total := !total + Blind.Past.seen past;
    #{ bid = price !total; bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
