@@ stateless

(** Last observation at or before a time, in Unix seconds. Source times
    must be nondecreasing and free of NaNs. Equal times match the last
    occurrence. A NaN query or no match gives [-1]. Infinities compare
    as usual. Lengths count reserved, populated rows, up to [max_int]
    (2{^31} - 1 in the browser). Negative lengths raise [Invalid_argument].

    {[
      let cursor = Asof.create () in
      Asof.find cursor times ~n (Float_u.of_float 1_700_000_000.)
    ]} *)

type t : mutable_data

val create : unit -> t
(** O(1) space and time. *)

val find : t -> Column.t -> n:int -> float# -> int [@@zero_alloc]
(** Search the first [n] times. The cursor is only a hint. After appending
    or prepending, pass the updated length, with no reset. Indices are
    relative to the current front. O(n + m) for [m] increasing queries
    over an append-only column, O(log n) worst case per jump either way. *)

val join : Column.t -> n:int -> queries:Column.t -> m:int -> dst:int array -> unit [@@zero_alloc]
(** Write answers for the first [m] queries to the first [m] slots of [dst].
    Non-NaN queries must be nondecreasing. O(n + m) time, O(1) extra space.
    @raise Invalid_argument if [dst] is too short. *)
