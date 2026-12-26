module Array = struct
  include Array
  let check a i = if i < 0 || i >= length a then failwith "array bounds"
  let unsafe_get (a : int array) i = check a i; a.(i)
  let unsafe_set (a : int array) i x = check a i; a.(i) <- x
end

module Grow = struct
  include Colstore.Grow
  let fail_next = ref false

  let[@zero_alloc] ints_keep a n ~fill =
    if !fail_next then (fail_next := false; raise Out_of_memory);
    Colstore.Grow.ints_keep a n ~fill
end

module Sys = struct
  include Sys
  let max_array_length =
    if Array.length argv > 1 && argv.(1) = "capacity" then 256 else max_array_length
end
