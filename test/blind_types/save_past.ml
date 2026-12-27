open Pure

let quote () =
  Blind.strategy ~start:(fun () -> ref None) (fun previous past ->
    previous := Some past;
    #(Blind.no_bid, Blind.no_ask))
