@@ stateless

(** Buffer growth for functions checked with [[@zero_alloc]].

    Growth allocates, but buffers grow by half again, so it is amortised
    and rare. These functions are excluded from the check
    ([[@zero_alloc assume]]) so that growing callers can still be checked:
    every other allocation in them is an error. [grep "zero_alloc assume"]
    lists every exclusion. New floats start at 0. *)

val floats : int -> Float.Array.t [@@zero_alloc]
val ints : int -> int array [@@zero_alloc]

val next : have:int -> need:int -> int [@@zero_alloc]
(** The size to grow to: [need], or half again [have] if that is more. *)

val floats_keep : Float.Array.t -> int -> int -> Float.Array.t [@@zero_alloc]
(** [floats_keep a keep n]: length [n], starting with [a]'s first [keep]. *)

val ints_keep : int array -> int -> fill:int -> int array [@@zero_alloc]
(** [ints_keep a n ~fill]: length [n], [a] then [fill]. *)

val strings_keep : string array -> int -> string array [@@zero_alloc]
(** [strings_keep a n]: length [n], [a] then [""]. *)

val blit_ints : int array -> int -> int array -> int -> int -> unit [@@zero_alloc]
(** [Array.blit] for ints alone, and faster for it. Ranges may overlap.
    @raise Invalid_argument if either is out of bounds. *)
