open Pure

let quote (price : (int -> int) @ stateless) =
  Blind.strategy ~start:(fun () -> ref 0) (fun total past ->
    total := !total + Blind.Past.seen past;
    #(price !total, Blind.no_ask))
