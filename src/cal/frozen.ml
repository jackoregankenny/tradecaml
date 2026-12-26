(* The same primitives as Stdlib_stable.Iarray. Linking the whole
   Stdlib_stable module brings Hashtbl, Random and Printf into the JS
   bundle. Freeze only fresh arrays whose mutable aliases cannot escape. *)
external freeze : ('a : value mod separable). 'a array -> 'a iarray @@ portable = "%array_to_iarray"
external length : ('a : value mod separable). 'a iarray -> int @@ portable = "%array_length"
external get : ('a : value mod separable). 'a iarray -> int -> 'a @@ portable = "%array_safe_get"

let init n f = freeze (Array.init n f)
let of_list xs = freeze (Array.of_list xs)
let to_list a = List.init (length a) (get a)
