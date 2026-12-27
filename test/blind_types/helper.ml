open Pure

let quote (price : int -> int) =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    #{ bid = price (Blind.Past.event past); bid_size = 1; ask = Blind.no_ask; ask_size = 0 })

let latest = ref 0
let price _ = !latest
let strategy : int Blind.strategy = quote price
