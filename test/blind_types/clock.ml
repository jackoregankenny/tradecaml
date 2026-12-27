open Pure

let quote () =
  Blind.strategy ~start:(fun () -> Sys.time ()) (fun time _ ->
    #(int_of_float time, Blind.no_ask))
