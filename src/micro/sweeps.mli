(** Runs of consecutive prints on one aggressor side. A new print joins
    the run if it is at most [gap] seconds after the previous print.
    Unknown sides join only other unknowns. This is a grouping heuristic,
    not an order identifier.

    {[
      let s = Sweeps.create ~gap:0.001 () in
      Sweeps.update s tape;
      let c = Sweeps.columns s in
      Table.Source.of_columns ~nums:[| c.time; c.size; c.vwap |]
        ~texts:[||] ~length:(Sweeps.length s)
    ]} *)

type t : mutable_data

val create : ?gap:float -> unit -> t
(** O(1). Default zero (same timestamp).
    @raise Invalid_argument for a negative or non-finite gap. *)

val update : t -> Md.Trades.t -> unit [@@zero_alloc]
(** Follow the same tape. O(1) amortised per new print, allocating only
    on growth. A prepend replays the tape in O(trades).
    @raise Invalid_argument for non-finite times, prices or sizes, or
    negative sizes. Per-run volume and price differences must fit a float. *)

val length : t -> int [@@zero_alloc]
(** O(1). Number of rows including the live one, up to [max_int]. *)

val first_edit : t -> int [@@zero_alloc]
(** O(1). First row written by the latest update, or [max_int] if none.
    Read after each update. For a table with [n] rows, refresh if below
    [n - 1], otherwise notify a change if equal to [n - 1] before placing
    any appended rows. A prepend can merge at the join but never removes
    a boundary between existing prints, so length never decreases. *)

val time : t -> int -> float
val size : t -> int -> float
val first_price : t -> int -> float
val last_price : t -> int -> float
val vwap : t -> int -> float
val prints : t -> int -> int [@@zero_alloc]
val side : t -> int -> Md.Trades.side [@@zero_alloc]
(** O(1) by zero-based row, oldest first. First time in Unix seconds,
    total size and prices in tape units. Zero sizes count as prints and
    set endpoints but have no weight. VWAP is NaN at zero total size.
    @raise Invalid_argument outside [0 .. length t - 1]. *)

type columns = {
  time : Column.t;
  size : Column.t;
  first_price : Column.t;
  last_price : Column.t;
  vwap : Column.t;
  prints : Column.t;
  side : Column.t;
}

val columns : t -> columns [@@zero_alloc]
(** O(1). Stable borrowed columns for [Table.Source.of_columns]. Read only,
    within the current length. Side is +1 for buy, -1 for sell and 0 for
    unknown. Print counts are exact up to 2{^53} or [max_int], whichever
    is smaller. *)
