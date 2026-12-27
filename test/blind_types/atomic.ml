let latest = Atomic.make 0

let quote () =
  Blind.strategy ~start:(fun () -> ()) (fun () _ ->
    #(Atomic.get latest, Blind.no_ask))
