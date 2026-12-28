@@ stateless portable

(** The fields of a message being written, in the order you add them.
    {!Session.send} lends you one, and writes the header, the length and the
    checksum around them.

    A tag must be positive, and not one the session writes: 8, 9, 10, 34, 35, 43,
    49, 52, 56 and 122. A value can't be empty or, outside {!data}, contain the
    separator, byte 1. Anything else raises [Invalid_argument]. All are checked
    [[@zero_alloc]]. *)

type t = Wire.writer

val int : t @ local -> int -> int -> unit [@@zero_alloc]
(** The tag, then the value. *)

val char : t @ local -> int -> char -> unit [@@zero_alloc]
val bool : t @ local -> int -> bool -> unit [@@zero_alloc]
val string : t @ local -> int -> string -> unit [@@zero_alloc]

val scaled : t @ local -> int -> int -> places:int -> unit [@@zero_alloc]
(** [scaled w 44 10125 ~places:2] is [44=101.25]. Zeros at the end are left off,
    and the point with them.
    @raise Invalid_argument unless [places] is from 0 to 18. *)

val time : t @ local -> int -> int -> unit [@@zero_alloc]
(** Nanoseconds since 1970 as a [UTCTimestamp], in milliseconds, rounding down. *)

val data : t @ local -> length:int -> int -> string -> unit [@@zero_alloc]
(** [data w ~length:95 96 s] adds [s], whatever is in it, with its length in the
    field before.
    @raise Invalid_argument unless FIX pairs these two tags. The other side has to
    know the pair, or it would take what is in [s] for fields and messages. *)
