let quote h =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let at = Blind.Past.event past in
    #(Hindsight.fill h ~at ~side:Buy ~price:100, Blind.no_ask))
