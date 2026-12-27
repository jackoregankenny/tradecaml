open Pure

let quote (prices : int array) =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    #{ bid = prices.(Blind.Past.event past + 1); bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
