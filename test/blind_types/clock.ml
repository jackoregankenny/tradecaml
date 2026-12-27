open Pure

let quote () =
  Blind.strategy ~start:(fun () -> Sys.time ()) (fun time _ ->
    #{ bid = int_of_float time; bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
