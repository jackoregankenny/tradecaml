open Pure

let quote () =
  let last = ref 0 in
  Blind.strategy ~start:(fun () -> last) (fun state _ ->
    #(!state, Blind.no_ask))
