(** The parts of the standard library whose answer depends on nothing but
    their arguments, declared so.

    OxCaml's [stateless] functions may not touch any mutable state they were
    not given, and may only call other stateless functions. The compiler infers
    this, but the standard library does not promise it yet, not even for [( + )].
    With [open Pure] the compiler knows these operations are stateless:

    {[
      open Pure
      let spread : (int -> int -> int) @ stateless = fun bid ask -> ask - bid
    ]}

    What is missing is missing on purpose: clocks, files, printing, global
    random numbers and atomics. Calling one from a stateless function is a
    type error.

    We use the standard library's primitives, with narrower types for
    structural comparisons. The compiler takes the word [stateless] on trust, so a
    primitive belongs here only if it reads and writes nothing except its
    arguments. Raising an exception is allowed. *)

external raise : ('a : value_or_null). exn -> 'a @ portable unique @@ stateless = "%reraise"

let[@inline never] invalid_arg message = raise (Invalid_argument message)
let[@inline never] failwith message = raise (Failure message)

(** {2 Comparison and logic}

    Structural comparison walks even the hidden fields of an abstract
    value. It could read a ref inside an exception, or see a future NaN
    by comparing a cursor with itself. Compare immediate values (ints,
    chars, constant constructors) here, floats with [Float.(x < y)] and
    strings with [String.equal] or [String.compare]. Compare records
    field by field. Physical equality never inspects the fields. *)

external ( = ) : ('a : immediate). ('a[@local_opt]) -> ('a[@local_opt]) -> bool @@ stateless = "%equal"
external ( <> ) : ('a : immediate). ('a[@local_opt]) -> ('a[@local_opt]) -> bool @@ stateless = "%notequal"
external ( < ) : ('a : immediate). ('a[@local_opt]) -> ('a[@local_opt]) -> bool @@ stateless = "%lessthan"
external ( > ) : ('a : immediate). ('a[@local_opt]) -> ('a[@local_opt]) -> bool @@ stateless = "%greaterthan"
external ( <= ) : ('a : immediate). ('a[@local_opt]) -> ('a[@local_opt]) -> bool @@ stateless = "%lessequal"
external ( >= ) : ('a : immediate). ('a[@local_opt]) -> ('a[@local_opt]) -> bool @@ stateless = "%greaterequal"
external compare : ('a : immediate). ('a[@local_opt]) -> ('a[@local_opt]) -> int @@ stateless = "%compare"
external ( == ) : ('a : value_or_null). ('a[@local_opt]) -> ('a[@local_opt]) -> bool @@ stateless = "%eq"
external ( != ) : ('a : value_or_null). ('a[@local_opt]) -> ('a[@local_opt]) -> bool @@ stateless = "%noteq"
external not : (bool[@local_opt]) -> bool @@ stateless = "%boolnot"
external ( && ) : (bool[@local_opt]) -> (bool[@local_opt]) -> bool @@ stateless = "%sequand"
external ( || ) : (bool[@local_opt]) -> (bool[@local_opt]) -> bool @@ stateless = "%sequor"

(** {2 Integers} *)

external ( ~- ) : (int[@local_opt]) -> int @@ stateless = "%negint"
external succ : (int[@local_opt]) -> int @@ stateless = "%succint"
external pred : (int[@local_opt]) -> int @@ stateless = "%predint"
external ( + ) : (int[@local_opt]) -> (int[@local_opt]) -> int @@ stateless = "%addint"
external ( - ) : (int[@local_opt]) -> (int[@local_opt]) -> int @@ stateless = "%subint"
external ( * ) : (int[@local_opt]) -> (int[@local_opt]) -> int @@ stateless = "%mulint"
external ( / ) : (int[@local_opt]) -> (int[@local_opt]) -> int @@ stateless = "%divint"
external ( mod ) : (int[@local_opt]) -> (int[@local_opt]) -> int @@ stateless = "%modint"
external ( land ) : (int[@local_opt]) -> (int[@local_opt]) -> int @@ stateless = "%andint"
external ( lor ) : (int[@local_opt]) -> (int[@local_opt]) -> int @@ stateless = "%orint"
external ( lxor ) : (int[@local_opt]) -> (int[@local_opt]) -> int @@ stateless = "%xorint"
external ( lsl ) : (int[@local_opt]) -> (int[@local_opt]) -> int @@ stateless = "%lslint"
external ( lsr ) : (int[@local_opt]) -> (int[@local_opt]) -> int @@ stateless = "%lsrint"
external ( asr ) : (int[@local_opt]) -> (int[@local_opt]) -> int @@ stateless = "%asrint"

let[@inline] lnot x = x lxor -1
let[@inline] abs x = if x >= 0 then x else -x
let min_int = Stdlib.min_int
let max_int = Stdlib.max_int

module Int = struct
  type t = int

  let[@inline] min (a : int) (b : int) = if a <= b then a else b
  let[@inline] max (a : int) (b : int) = if a >= b then a else b
  let[@inline] equal (a : int) (b : int) = a = b
  let[@inline] compare (a : int) (b : int) = compare a b
  let abs = abs
end

(** {2 Floats} *)

external ( ~-. ) : (float[@local_opt]) -> (float[@local_opt]) @@ stateless = "%negfloat"
external ( +. ) : (float[@local_opt]) -> (float[@local_opt]) -> (float[@local_opt]) @@ stateless = "%addfloat"
external ( -. ) : (float[@local_opt]) -> (float[@local_opt]) -> (float[@local_opt]) @@ stateless = "%subfloat"
external ( *. ) : (float[@local_opt]) -> (float[@local_opt]) -> (float[@local_opt]) @@ stateless = "%mulfloat"
external ( /. ) : (float[@local_opt]) -> (float[@local_opt]) -> (float[@local_opt]) @@ stateless = "%divfloat"
external ( ** ) : float -> float -> float @@ stateless = "caml_power_float" "pow" [@@unboxed] [@@noalloc]
external abs_float : (float[@local_opt]) -> (float[@local_opt]) @@ stateless = "%absfloat"
external sqrt : float -> float @@ stateless = "caml_sqrt_float" "sqrt" [@@unboxed] [@@noalloc]
external exp : float -> float @@ stateless = "caml_exp_float" "exp" [@@unboxed] [@@noalloc]
external log : float -> float @@ stateless = "caml_log_float" "log" [@@unboxed] [@@noalloc]
external float_of_int : (int[@local_opt]) -> (float[@local_opt]) @@ stateless = "%floatofint"
external int_of_float : (float[@local_opt]) -> int @@ stateless = "%intoffloat"

let infinity = Stdlib.infinity
let neg_infinity = Stdlib.neg_infinity
let nan = Stdlib.nan

module Float = struct
  type t = float

  external of_int : (int[@local_opt]) -> (float[@local_opt]) @@ stateless = "%floatofint"
  external to_int : (float[@local_opt]) -> int @@ stateless = "%intoffloat"
  external abs : (float[@local_opt]) -> (float[@local_opt]) @@ stateless = "%absfloat"
  external round : float -> float @@ stateless = "caml_round_float" "caml_round" [@@unboxed] [@@noalloc]
  external floor : float -> float @@ stateless = "caml_floor_float" "floor" [@@unboxed] [@@noalloc]
  external ceil : float -> float @@ stateless = "caml_ceil_float" "ceil" [@@unboxed] [@@noalloc]
  external expm1 : float -> float @@ stateless = "caml_expm1_float" "caml_expm1" [@@unboxed] [@@noalloc]

  external log : float -> float @@ stateless = "caml_log_float" "log" [@@unboxed] [@@noalloc]
  external sqrt : float -> float @@ stateless = "caml_sqrt_float" "sqrt" [@@unboxed] [@@noalloc]
  external sign_bit : (float[@unboxed]) -> bool @@ stateless = "caml_signbit_float" "caml_signbit" [@@noalloc]

  external ( = ) : (float[@local_opt]) -> (float[@local_opt]) -> bool @@ stateless = "%equal"
  external ( <> ) : (float[@local_opt]) -> (float[@local_opt]) -> bool @@ stateless = "%notequal"
  external ( < ) : (float[@local_opt]) -> (float[@local_opt]) -> bool @@ stateless = "%lessthan"
  external ( > ) : (float[@local_opt]) -> (float[@local_opt]) -> bool @@ stateless = "%greaterthan"
  external ( <= ) : (float[@local_opt]) -> (float[@local_opt]) -> bool @@ stateless = "%lessequal"
  external ( >= ) : (float[@local_opt]) -> (float[@local_opt]) -> bool @@ stateless = "%greaterequal"
  external compare : (float[@local_opt]) -> (float[@local_opt]) -> int @@ stateless = "%compare"

  let infinity = infinity
  let neg_infinity = neg_infinity
  let nan = nan
  let min_float = Stdlib.Float.min_float
  let[@inline] is_nan x = x <> x
  let[@inline] is_finite x = x -. x = 0.
  let[@inline] is_infinite x = 1. /. x = 0.
  let[@inline] equal a b = Int.equal (compare a b) 0

  (* As in the standard Float: NaN if either is, and -0. below +0. *)
  let[@inline] min x y =
    if y > x || (not (sign_bit y) && sign_bit x) then
      if is_nan y then y else x
    else if is_nan x then x else y

  let[@inline] max x y =
    if y > x || (not (sign_bit y) && sign_bit x) then
      if is_nan x then x else y
    else if is_nan y then y else x

  module Array = struct
    type t = floatarray

    external length : t -> int @@ stateless = "%floatarray_length"
    external unsafe_get : t -> int -> float @@ stateless = "%floatarray_unsafe_get"
    external unsafe_set : t -> int -> float -> unit @@ stateless = "%floatarray_unsafe_set"
    external unsafe_blit : t -> int -> t -> int -> int -> unit @@ stateless = "caml_floatarray_blit" [@@noalloc]

    open struct
      external allocate : int -> t @@ stateless = "caml_floatarray_create"
      external fill : t -> int -> int -> float -> unit @@ stateless = "caml_array_fill"
    end

    (* The standard [create] leaves whatever the memory held before, so
       reading it would tell a function more than its arguments do. *)
    let create n =
      let a = allocate n in
      fill a 0 n 0.;
      a
  end
end

module Float_u = struct
  type t = float#

  external to_float : t -> (float[@local_opt]) @@ stateless = "%box_float" [@@warning "-187"]
  external of_float : (float[@local_opt]) -> t @@ stateless = "%unbox_float" [@@warning "-187"]
end

module String = struct
  type t = string

  external equal : (t[@local_opt]) -> (t[@local_opt]) -> bool @@ stateless = "caml_string_equal" [@@noalloc]
  external compare : (t[@local_opt]) -> (t[@local_opt]) -> int @@ stateless = "%compare"
end

(** {2 References, arrays and pairs}

    A stateless function can use the ones it makes or is given. One it only
    captured, it can neither read nor write, except for array lengths. *)

external ref : ('a : value_or_null). 'a -> ('a ref[@local_opt]) @@ stateless = "%makemutable"
external ( ! ) : ('a : value_or_null). ('a ref[@local_opt]) -> 'a @@ stateless = "%field0"
external ( := ) : ('a : value_or_null). ('a ref[@local_opt]) -> 'a -> unit @@ stateless = "%setfield0"
external incr : (int ref[@local_opt]) -> unit @@ stateless = "%incr"
external decr : (int ref[@local_opt]) -> unit @@ stateless = "%decr"
external ignore : ('a : value_or_null). 'a -> unit @@ stateless = "%ignore"
external fst : ('a * 'b[@local_opt]) -> ('a[@local_opt]) @@ stateless = "%field0_immut"
external snd : ('a * 'b[@local_opt]) -> ('b[@local_opt]) @@ stateless = "%field1_immut"

module Array = struct
  external length : ('a : value_or_null mod separable). ('a array[@local_opt]) @ immutable -> int @@ stateless
    = "%array_length"
  external get : ('a : value_or_null mod separable). ('a array[@local_opt]) -> int -> 'a @@ stateless
    = "%array_safe_get"
  external set : ('a : value_or_null mod separable). ('a array[@local_opt]) -> int -> 'a -> unit @@ stateless
    = "%array_safe_set"
  external unsafe_get : ('a : value_or_null mod separable). ('a array[@local_opt]) -> int -> 'a @@ stateless
    = "%array_unsafe_get"
  external unsafe_set : ('a : value_or_null mod separable). ('a array[@local_opt]) -> int -> 'a -> unit @@ stateless
    = "%array_unsafe_set"
  external make : ('a : value_or_null mod separable). int -> 'a -> 'a array @@ stateless = "caml_array_make"
  external unsafe_blit : ('a : value_or_null mod separable).
    'a array -> int -> 'a array -> int -> int -> unit @@ stateless = "caml_array_blit"

  let blit src sofs dst dofs len =
    if len < 0 || sofs < 0 || sofs > length src - len || dofs < 0 || dofs > length dst - len then
      invalid_arg "Array.blit";
    unsafe_blit src sofs dst dofs len

  (* As in Array.map, visit each index of the nonempty input once. *)
  let map f a =
    let n = length a in
    if n = 0 then [||]
    else begin
      let r = make n (f (unsafe_get a 0)) in
      for i = 1 to n - 1 do unsafe_set r i (f (unsafe_get a i)) done;
      r
    end
end
