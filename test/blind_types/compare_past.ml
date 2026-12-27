open Pure

(* A NaN anywhere in the day would make this true. *)
let quote () =
  Blind.strategy ~start:(fun () -> ()) (fun () past ->
    #((if past <> past then 100 else Blind.no_bid), Blind.no_ask))
