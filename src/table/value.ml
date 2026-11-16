let[@inline always] is_nan (x : float) = x <> x

let[@inline always] num_cmp d (x : float) (y : float) =
  if x < y then -d
  else if x > y then d
  else if x = y then 0
  else if is_nan x then if is_nan y then 0 else 1
  else -1

let[@zero_alloc] bytes_cmp (a : string) (b : string) =
  let n = Int.min (String.length a) (String.length b) and i = ref 0 in
  while !i < n && Char.equal (String.unsafe_get a !i) (String.unsafe_get b !i) do
    incr i
  done;
  if !i < n then Char.code (String.unsafe_get a !i) - Char.code (String.unsafe_get b !i)
  else String.length a - String.length b

let[@zero_alloc] text_cmp d (x : string) (y : string) =
  match (String.length x = 0, String.length y = 0) with
  | true, true -> 0
  | true, false -> 1
  | false, true -> -1
  | false, false -> d * Int.compare (bytes_cmp x y) 0

let[@inline always] num_eq (x : float) (y : float) = x = y || (is_nan x && is_nan y)
let[@zero_alloc] text_eq a b = String.length a = String.length b && bytes_cmp a b = 0

(* Unboxed natively; under js_of_ocaml an Int64 is an object, so grouping
   on a numeric column allocates there. *)
let[@inline always] num_hash (x : float) =
  if x = 0. then 0
  else if is_nan x then 1
  else
    let b = Int64.bits_of_float x in
    Int64.to_int b lxor Int64.to_int (Int64.shift_right_logical b 32)

(* FNV-1a, with constants under 2^31 so js_of_ocaml's 32-bit ints agree. *)
let[@zero_alloc] text_hash s =
  let h = ref 0x011c9dc5 in
  for i = 0 to String.length s - 1 do
    h := (!h lxor Char.code (String.unsafe_get s i)) * 0x01000193
  done;
  !h

(* Lengths hoisted and no helper call: this is the quick search's inner loop. *)
let[@zero_alloc] contains s n =
  let ls = String.length s and ln = String.length n in
  let found = ref (ln = 0) and i = ref 0 in
  while (not !found) && !i + ln <= ls do
    let j = ref 0 in
    while !j < ln && Char.equal (Char.lowercase_ascii (String.unsafe_get s (!i + !j))) (String.unsafe_get n !j) do
      incr j
    done;
    if !j = ln then found := true else incr i
  done;
  !found
