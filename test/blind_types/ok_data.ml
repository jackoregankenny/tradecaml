open Pure

type tick = { symbol : string; price : float }

let quote ~symbols ~limit =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let { symbol; price } = Blind.Past.seen past in
    let bid =
      match symbols with
      | first :: _ when String.equal first symbol && Float.(price < limit) -> int_of_float price
      | _ -> Blind.no_bid
    in
    #{ bid = bid; bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
