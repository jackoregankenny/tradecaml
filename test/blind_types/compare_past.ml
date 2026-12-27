open Pure

(* A NaN anywhere in the day would make this true. *)
let quote () =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    #{ bid = (if past <> past then 100 else Blind.no_bid); bid_size = 1; ask = Blind.no_ask; ask_size = 0 })
