let quote () =
  Blind.strategy ~start:(fun () -> ()) (fun () _ ->
    #{ bid = Random.int 100; bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
