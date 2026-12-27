open Pure

let quote () =
  Blind.strategy ~start:(fun () -> ref None) (fun previous past ->
    previous := Some past;
    #{ bid = Blind.no_bid; bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
