let quote day other =
  Blind.strategy ~start:(fun () -> ()) (fun () _ ->
    let result = Blind.run day ~delay:0 ~post_only:true other in
    #{ bid = result.cash; bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
