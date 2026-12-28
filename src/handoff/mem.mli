@@ portable

(* The memory two domains share, and all of it. [Ring] and [Latest] touch nothing
   shared except through here, so that the tests can put another [Mem] in its place
   and try every order in which two domains could take their steps.

   Positions aren't checked. Every caller says why its own are in range. *)

(* One int. Reading it shows you everything the domain that wrote it had done by then. *)
module Shared : sig
  type t : sync_data

  val create : int -> t

  val alone : int -> t
  (* On a cache line of its own, 64 bytes on x86 and 128 on Arm. *)

  val get : t -> int [@@zero_alloc]
  val set : t -> int -> unit [@@zero_alloc]

  val exchange : t -> int -> int [@@zero_alloc]
  (* Set it, and return what it was, in one step. *)
end

(* Plain 64-bit words, 0 at first. One domain must never write a word while another
   reads or writes it. The compiler can't see that they take turns: it is for the
   [Shared]s to arrange, and for the tests to check. *)
module Words : sig
  type t : sync_data

  val most : int
  val create : int -> t
  val int : t -> int -> int [@@zero_alloc]
  val set_int : t -> int -> int -> unit [@@zero_alloc]
  val float : t -> int -> float# [@@zero_alloc]
  val set_float : t -> int -> float# -> unit [@@zero_alloc]

  val move : t -> t -> int -> int -> unit [@@zero_alloc]
  (* [move row into at n] copies all [n] words of [row], and makes them 0. *)
end
