let latest = Atomic.make 0

let quote () =
  Blind.strategy ~start:(fun () -> ()) (fun () _ ->
    #{ bid = Atomic.get latest; bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
