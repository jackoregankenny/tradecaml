let quote day other =
  Blind.strategy ~start:(fun () -> ()) (fun () _ ->
    let result = Blind.run day ~delay:0 ~post_only:true other in
    #(result.cash, Blind.no_ask))
