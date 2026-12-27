open Pure

exception Price of int ref

let latest = Price (ref 100)
let target = Price (ref 101)

let quote () =
  Blind.strategy ~start:(fun () -> ()) (fun () _ ->
    #{ bid = (if latest = target then 101 else 100); bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
