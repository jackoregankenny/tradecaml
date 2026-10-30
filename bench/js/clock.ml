open Js_of_ocaml

let now () : float =
  Js.Unsafe.meth_call (Js.Unsafe.get Js.Unsafe.global "performance") "now" [||]
