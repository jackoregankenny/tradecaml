open Pure

let quote (price : int -> int) =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    #(price (Blind.Past.event past), Blind.no_ask))

let latest = ref 0
let price _ = !latest
let strategy : int Blind.strategy = quote price
