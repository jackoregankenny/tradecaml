open Pure

let quote (prices : int array) =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    #(prices.(Blind.Past.event past + 1), Blind.no_ask))
