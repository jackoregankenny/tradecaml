let maker slot (prices : int array) day =
  let open Pure in
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    let size = if Blind.Past.time past = slot then 1 else 0 in
    let bid_size = if prices.(day + 1) < 100 then 0 else size in
    #{ bid = 99; bid_size; ask = 101; ask_size = size })
