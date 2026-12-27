open Pure

let quote () =
  let last = ref 0 in
  Blind.strategy ~start:(fun () -> last) (fun state _ ->
    #{ bid = !state; bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
