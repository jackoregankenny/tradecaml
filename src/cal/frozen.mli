@@ portable

external length : ('a : value mod separable). 'a iarray -> int = "%array_length"
external get : ('a : value mod separable). 'a iarray -> int -> 'a = "%array_safe_get"
val init : int -> (int -> 'a) -> 'a iarray
val of_list : 'a list -> 'a iarray
val to_list : 'a iarray -> 'a list
