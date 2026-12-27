open Pure

exception Price of int ref

let latest = Price (ref 100)
let target = Price (ref 101)

let quote () =
  Blind.strategy ~start:(fun () -> ()) (fun () _ ->
    #((if latest = target then 101 else 100), Blind.no_ask))
