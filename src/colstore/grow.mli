(** Buffer growth for functions checked with [[@zero_alloc]].

    Growth allocates, but only when a frame needs more room than any before
    it (buffers grow by half again), so these are assumed allocation-free
    ([[@zero_alloc assume]]) and every other allocation in a checked caller
    is still an error. The few slow paths that grow structures in place are
    marked the same way: [grep "zero_alloc assume"] lists them all. *)

val floats : int -> Float.Array.t [@@zero_alloc]
val ints : int -> int array [@@zero_alloc]

val floats_keep : Float.Array.t -> int -> int -> Float.Array.t [@@zero_alloc]
(** [floats_keep a keep n]: length [n], starting with [a]'s first [keep]. *)

val blit_ints : int array -> int -> int array -> int -> int -> unit [@@zero_alloc]
(** [Array.blit], which doesn't allocate on int arrays. *)
