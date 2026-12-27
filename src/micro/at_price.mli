@@ portable

(** Session volume at integer ticks, in nonnegative integer lots. All
    [int] prices are valid. Each counter saturates independently at
    [max_int] (2{^31} - 1 in JavaScript).

    {[
      let v = At_price.create () in
      At_price.add v ~price:(-1) ~size:3 ~side:Unknown;
      assert (At_price.total v (-1) = 3 && At_price.buy v (-1) = 0)
    ]}

    Storage is proportional to the number P of distinct 32-tick pages
    traded, up to [Sys.max_array_length / 96] pages. A lookup costs O(1)
    on the last page, O(log P) otherwise. *)

type t : mutable_data
val create : unit -> t
(** Empty, O(1). *)

val add : t -> price:int -> size:int -> side:Md.Trades.side -> unit [@@zero_alloc]
(** One lookup, O(P) on a new page. Unknown contributes only to {!total}.
    Zero does nothing. Raises [Invalid_argument] for negative lots or
    exhausted page capacity. *)

val update : t -> Md.Trades.t -> Md.Instrument.t -> unit [@@zero_alloc]
(** One {!add} per new print, initially the whole tape. Use one tape and
    instrument per [t], and don't mix in {!add}. History put in front of
    the tape is counted too, by replaying it all, unless {!clear} has
    started a later session.
    Rounds with [Instrument]. Raises [Invalid_argument] for a shorter tape,
    negative sizes, failed conversions or exhausted page capacity before
    applying any prints. *)

val buy : t -> int -> int [@@zero_alloc]
val sell : t -> int -> int [@@zero_alloc]
val total : t -> int -> int [@@zero_alloc]
(** One lookup each, zero for an untraded price. *)

val clear : t -> unit
(** Start an empty session, from the next print. O(1). *)

val version : t -> int [@@zero_alloc]
(** Counts changes and clears, O(1). Check before a full counter cycle
    (2{^32} increments in JavaScript). *)

val changed_lo : t -> since:int -> int [@@zero_alloc]
val changed_hi : t -> since:int -> int [@@zero_alloc]
(** Inclusive bounds on changed ticks, O(changes) up to 64. Empty
    [(max_int, min_int)] if unchanged, [(min_int, max_int)] after a
    clear or more than 64 changes. Readers keep independent versions. *)
