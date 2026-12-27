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

let[@zero_alloc assume] [@inline never] ints_keep a n ~fill =
  let b = Array.make n fill in
  Array.blit a 0 b 0 (Int.min n (Array.length a));
  b

let[@zero_alloc assume] [@inline never] strings_keep a n =
  let b = Array.make n "" in
  Array.blit a 0 b 0 (Int.min n (Array.length a));
  b

(* Not growth, but the checker treats every C call as allocating, and
   caml_array_blit only allocates to box floats, which an int array has none of. *)
let[@zero_alloc assume] [@inline never] blit_ints (a : int array) i (b : int array) j n =
  Array.blit a i b j n
