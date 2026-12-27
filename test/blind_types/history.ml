let quote h =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let at = Blind.Past.event past in
    #{ bid = Hindsight.fill h ~at ~side:Buy ~price:100; bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
