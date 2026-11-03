(* The hot paths' only allocation is growing a buffer, when a frame needs more
   room than any before it. These are assumed allocation-free so that callers
   can be checked with [@zero_alloc]; anything else they allocate is an error. *)

let[@zero_alloc assume] [@inline never] floats n = Float.Array.create n
let[@zero_alloc assume] [@inline never] ints n = Array.make n 0

let[@zero_alloc assume] [@inline never] floats_keep a keep n =
  let b = Float.Array.create n in
  Float.Array.blit a 0 b 0 keep;
  b

(* Not growth, but the checker treats every C call as allocating, and
   caml_array_blit only allocates to box floats, which an int array has none of. *)
let[@zero_alloc assume] [@inline never] blit_ints (a : int array) i (b : int array) j n =
  Array.blit a i b j n
