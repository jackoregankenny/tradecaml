(* Minimal untyped JavaScript FFI, declared directly on js_of_ocaml runtime
   primitives. Not linking the Js_of_ocaml library keeps Printf (pulled in
   by its exception printers) out of the bundle. *)

type t

external inj : 'a -> t = "%identity"
external get : t -> string -> t = "caml_js_get"
external set : t -> string -> t -> unit = "caml_js_set"
external meth : t -> string -> t array -> t = "caml_js_meth_call"
external fun_call : t -> t array -> t = "caml_js_fun_call"
external new_ : t -> t array -> t = "caml_js_new"
external obj : (string * t) array -> t = "caml_js_object"
external pure : string -> t = "caml_pure_js_expr"
external equals : t -> t -> bool = "caml_js_equals"
external jstr : string -> t = "caml_jsstring_of_string"
external ostr : t -> string = "caml_string_of_jsstring"
external jbool : bool -> t = "caml_js_from_bool"
external obool : t -> bool = "caml_js_to_bool"
external jarr : t array -> t = "caml_js_from_array"
external wrap : ('a -> 'b) -> t = "caml_js_wrap_callback"

(* Arity-strict: JS calls with fewer arguments pass undefined for the rest
   instead of getting back a partial application. *)
external wrap_strict : int -> ('a -> 'b) -> t = "caml_js_wrap_callback_strict"
external num : float -> t = "%identity"
external to_float : t -> float = "%identity"
external int : int -> t = "%identity"

let global = pure "globalThis"
let window = global
let null = pure "null"
let call = meth
let str = jstr
let bool = jbool
let arr = jarr
let to_int v = int_of_float (to_float v)
let to_bool = obool
let to_string = ostr
let fl o k = to_float (get o k)

(* Loose equality: true for both null and undefined. *)
let is_nullish v = equals v null
let fn0 (f : unit -> unit) = wrap f
let fn1 (f : t -> unit) = wrap f
let fn2 (f : t -> t -> t) = wrap_strict 2 f
let wrap1 (f : t -> unit) = wrap f
let fn6 (f : t -> t -> t -> t -> t -> t -> t) = wrap_strict 6 f
let document = get global "document"
let now () = to_float (meth (get global "performance") "now" [||])
let raf f = ignore (meth global "requestAnimationFrame" [| fn1 (fun t -> f (to_float t)) |])

let listen ?(passive = true) target ev f =
  ignore (meth target "addEventListener" [| jstr ev; fn1 f; obj [| ("passive", jbool passive) |] |])

let el tag = meth document "createElement" [| jstr tag |]
let append_child p c = ignore (meth p "appendChild" [| c |])
let remove e = ignore (meth e "remove" [||])
let style e k v = set (get e "style") k (jstr v)
let log v = ignore (meth (get global "console") "log" [| v |])
let float32_array n = new_ (get global "Float32Array") [| int n |]
let uint8_array n = new_ (get global "Uint8Array") [| int n |]
