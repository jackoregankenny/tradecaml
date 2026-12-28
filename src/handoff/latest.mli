@@ portable

(** The newest row for each of many keys, from one domain to another.

    A screen drawn sixty times a second has no use for the thousand quotes in between.
    It wants to know which instruments changed since it last looked, and how they stand
    now. The writer can publish as often as it likes, and is never held up. The reader
    gets each key that changed once, with its newest row, whole.

    {[
      let quotes = Latest.create ~keys:10_000 ~width:2

      (* The feed, for every quote, *)
      Latest.set w 0 bid; Latest.set w 1 ask;
      Latest.publish w instrument;

      (* and the screen, for every frame. An instrument may change again while you
         draw, so there has to be a limit. *)
      let rec draw most =
        let instrument = if most > 0 then Latest.next r else -1 in
        if instrument >= 0 then begin
          draw_quote instrument ~bid:(Latest.get r 0) ~ask:(Latest.get r 1);
          draw (most - 1)
        end
      in
      draw 10_000
    ]}

    Each side belongs to the domain that asked for it, as with {!Ring}. *)

type t : sync_data
type writer : mutable_data
type reader : mutable_data

val create : keys:int -> width:int -> t
(** Keys are [0 .. keys - 1], and a row is [width] numbers. O(keys * width) space.
    @raise Invalid_argument if either is less than 1, or three rows a key come to more
    than [Sys.max_string_length] bytes, at 8 a number. *)

val writer : t -> writer
(** The writing side, for this domain. There is only one.
    @raise Invalid_argument the second time. *)

val reader : t -> reader
(** The reading side, likewise. *)

(** {1 Writing} *)

val set : writer -> int -> int -> unit [@@zero_alloc]
(** [set w i n] makes field [i] of the row you are filling in [n]. Those you haven't set
    since the last {!publish} are 0.
    @raise Invalid_argument unless [0 <= i < width], as do the three like it. *)

val set_float : writer -> int -> float# -> unit [@@zero_alloc]

val publish : writer -> int -> unit [@@zero_alloc]
(** Make the row the newest for this key, and start on another. O(width), whatever the
    reader is doing.
    @raise Invalid_argument if there is no such key. The row is kept. *)

(** {1 Reading} *)

val next : reader -> int [@@zero_alloc]
(** A key published since it last came up here, or [-1] if there is none. Its row is the
    newest, counting all that were published before this call. Keys come in the order
    they first changed. If the writer keeps publishing there may always be another, so
    stop when you have had enough. The rest will wait. O(1). *)

val get : reader -> int -> int [@@zero_alloc]
(** Field [i] of that key's row, as it was at {!next}. If it was set as a float, use
    {!get_float}.
    @raise Invalid_argument also before the first key, or after [next] was [-1]. *)

val get_float : reader -> int -> float# [@@zero_alloc]
