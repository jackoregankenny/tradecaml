@@ portable

open Working

type event =
  | Step of int * int * int
  | Send of int * action * side * int * int
  | Accept of int * int * int
  | Fill of int * int * int
  | Close of int

val read : unit -> event list
val update : t -> limit:int -> unit
val take : t -> message
val accepted : t -> int -> price:int -> left:int -> unit
val filled : t -> int -> price:int -> lots:int -> unit
val closed : t -> int -> unit
