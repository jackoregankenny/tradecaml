@@ portable

(** Rows of numbers from one domain to another, all of them and in order.

    The domain that reads the feed fills in a row and pushes it. The one that trades on
    it takes rows as they come. Neither ever waits for the other, takes a lock or
    allocates.

    {[
      let ring = Ring.create ~width:2 ~capacity:1024

      (* On one domain, *)
      let w = Ring.writer ring in
      if not (Ring.full w) then begin
        Ring.set w 0 price; Ring.set w 1 lots;
        Ring.push w
      end

      (* and on the other. *)
      let r = Ring.reader ring in
      while Ring.next r do
        trade ~price:(Ring.get r 0) ~lots:(Ring.get r 1)
      done
    ]}

    Each side belongs to the domain that asked for it. The compiler won't let another
    one use it, as long as you start that with [Multicore] or [Domain.Safe]. The older
    [Domain.spawn] checks nothing. Nor can the compiler tell apart two threads on one
    domain, so use a side from only one of them. If a signal handler raises in the middle
    of a call, don't use that side again. *)

type t : sync_data
type writer : mutable_data
type reader : mutable_data

val create : width:int -> capacity:int -> t
(** Rows of [width] numbers, and room for at least [capacity] of them. O(width *
    capacity) space.
    @raise Invalid_argument if either is less than 1, or they come to more than
    [Sys.max_string_length] bytes, at 8 a number. *)

val writer : t -> writer
(** The writing side, for this domain. A ring has only one.
    @raise Invalid_argument the second time. *)

val reader : t -> reader
(** The reading side, likewise. *)

(** {1 Writing} *)

val set : writer -> int -> int -> unit [@@zero_alloc]
(** [set w i n] makes field [i] of the row you are filling in [n]. Those you haven't set
    since the last {!push} are 0.
    @raise Invalid_argument unless [0 <= i < width], as do the three like it. *)

val set_float : writer -> int -> float# -> unit [@@zero_alloc]

val full : writer -> bool [@@zero_alloc]
(** No room for another row. Whether to try again, drop the row or give up is up to
    you. To drop rows, ask before you set any fields: those of a row you don't push are
    still there for the next. *)

val push : writer -> unit [@@zero_alloc]
(** Send the row, and start on the next. O(width).
    @raise Invalid_argument if the ring is {!full}. The row is kept. *)

(** {1 Reading} *)

val next : reader -> bool [@@zero_alloc]
(** Go to the next row, or [false] if there is none yet. Either way the row you were at
    makes room for another. *)

val get : reader -> int -> int [@@zero_alloc]
(** Field [i] of the row you are at. If it was set as a float, use {!get_float}.
    @raise Invalid_argument also before the first row, or after [next] was [false]. *)

val get_float : reader -> int -> float# [@@zero_alloc]
