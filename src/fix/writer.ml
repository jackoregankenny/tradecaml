open Pure

type t = unit

let todo () = failwith "not written yet"
let int (_ @ local) _ _ = todo ()
let char (_ @ local) _ _ = todo ()
let bool (_ @ local) _ _ = todo ()
let string (_ @ local) _ _ = todo ()
let scaled (_ @ local) _ _ ~places:_ = todo ()
let time (_ @ local) _ _ = todo ()
let data (_ @ local) ~length:_ _ _ = todo ()
