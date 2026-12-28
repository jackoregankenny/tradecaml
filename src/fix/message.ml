open Pure

type t = unit

exception Invalid of { tag : int; reason : int }

let todo () = failwith "not written yet"
let kind (_ @ local) = todo ()
let seq (_ @ local) = todo ()
let sent (_ @ local) = todo ()
let again (_ @ local) = todo ()
let has (_ @ local) _ = todo ()
let int (_ @ local) _ = todo ()
let char (_ @ local) _ = todo ()
let bool (_ @ local) _ = todo ()
let scaled (_ @ local) _ ~places:_ = todo ()
let time (_ @ local) _ = todo ()
let is (_ @ local) _ _ = todo ()
let string (_ @ local) _ = todo ()
let group (_ @ local) _ ~tags:_ (_ @ local) = todo ()
let to_string (_ @ local) = todo ()
