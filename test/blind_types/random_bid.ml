let quote () =
  Blind.strategy ~start:(fun () -> ()) (fun () _ ->
    #(Random.int 100, Blind.no_ask))
