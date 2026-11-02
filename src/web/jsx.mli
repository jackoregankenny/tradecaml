(** Minimal untyped JavaScript FFI on js_of_ocaml runtime primitives.

    [meth o "m" [| a; b |]] with a literal array compiles to [o.m(a, b)]. *)

type t

external inj : 'a -> t = "%identity"
external get : t -> string -> t = "caml_js_get"
external set : t -> string -> t -> unit = "caml_js_set"
external meth : t -> string -> t array -> t = "caml_js_meth_call"
external fun_call : t -> t array -> t = "caml_js_fun_call"
external new_ : t -> t array -> t = "caml_js_new"
external obj : (string * t) array -> t = "caml_js_object"
external num : float -> t = "%identity"
external to_float : t -> float = "%identity"
external int : int -> t = "%identity"

val global : t
val window : t
val document : t
val null : t

val call : t -> string -> t array -> t
(** Same as {!meth}, but not inlined into a direct call. *)

val str : string -> t
val bool : bool -> t
val arr : t array -> t
val to_int : t -> int
val to_bool : t -> bool
val to_string : t -> string
val fl : t -> string -> float
(** [fl o k] reads numeric property [k]. *)

val is_nullish : t -> bool
val fn0 : (unit -> unit) -> t
val fn1 : (t -> unit) -> t
val fn2 : (t -> t -> t) -> t
(** Missing JS arguments arrive as [undefined] (as do those of {!fn6}). *)

val wrap1 : (t -> unit) -> t
val fn6 : (t -> t -> t -> t -> t -> t -> t) -> t
val now : unit -> float
(** [performance.now()] *)

val raf : (float -> unit) -> unit
val listen : ?passive:bool -> t -> string -> (t -> unit) -> unit
val el : string -> t
val append_child : t -> t -> unit
val remove : t -> unit
val style : t -> string -> string -> unit
val log : t -> unit
val float32_array : int -> t
val uint8_array : int -> t
