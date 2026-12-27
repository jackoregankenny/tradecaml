open Pure

(* The hot paths' only allocation is growing a buffer, amortised by growing
   by half again. Growth is excluded from the [@zero_alloc] check so callers
   can be checked; anything else they allocate is an error. *)

let[@zero_alloc assume] [@inline never] floats n = Float.Array.create n
let[@zero_alloc assume] [@inline never] ints n = Array.make n 0
let[@zero_alloc] next ~have ~need = Int.max need (have + (have / 2) + 8)

let[@zero_alloc assume] [@inline never] floats_keep a keep n =
  let b = Float.Array.create n in
  (* Both offsets are zero, so these are the two blit bounds. *)
  if keep < 0 || keep > Float.Array.length a || keep > n then invalid_arg "Float.array.blit";
  Float.Array.unsafe_blit a 0 b 0 keep;
  b

(* One memmove. Array.blit instead runs the write barrier for pointers on every
   element of an array in the major heap, and a loop fences every store on
   ARM. The runtime's copy for floats moves whole words without looking at
   them, and ints are as wide and need no barrier. *)
external unsafe_blit_ints : int array -> int -> int array -> int -> int -> unit @@ stateless
  = "caml_floatarray_blit" [@@noalloc]

let[@zero_alloc] blit_ints a i b j n =
  if n < 0 || i < 0 || i > Array.length a - n || j < 0 || j > Array.length b - n then invalid_arg "Grow.blit_ints";
  unsafe_blit_ints a i b j n

let[@zero_alloc assume] [@inline never] ints_keep a n ~fill =
  let b = Array.make n fill in
  blit_ints a 0 b 0 (Int.min n (Array.length a));
  b

let[@zero_alloc assume] [@inline never] strings_keep a n =
  let b = Array.make n "" in
  Array.blit a 0 b 0 (Int.min n (Array.length a));
  b
