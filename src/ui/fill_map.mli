@@ portable

(** Hypothetical tiny orders on a recorded or live {!Hindsight} day.
    Times are finite nondecreasing seconds, prices integer ticks strictly
    between [min_int] and [max_int] (32-bit ints in JS). Use scales where
    time differences, targets and weighted sums fit floats and half ticks
    fit exactly. Invalid inputs raise [Invalid_argument], and so do
    {!set_horizon}, {!probe}, {!raster} and {!by_distance} while the history
    has a closed event not yet appended. The other readers answer from what
    has been appended. Costs are O(1) unless noted. N is the number of
    closed events, limited as in {!Hindsight}. Only buffer growth allocates
    on checked paths.

    {[
      let h = Hindsight.create () in
      let m = Fill_map.create ~horizon:10. h in
      ignore (Hindsight.begin_event h);
      Hindsight.resized h ~side:Buy ~price:100 ~by:1;
      Hindsight.resized h ~side:Sell ~price:101 ~by:1;
      Hindsight.touch h ~bid:100 ~ask:101;
      Fill_map.append m ~time:0. ~bid:100 ~ask:101;
      assert (Fill_map.mid m 0 = 100.5)
    ]} *)

type t : mutable_data
type mode = Outcome | Wait

val create : horizon:float -> Hindsight.t -> t
(** Start with an empty history. Horizon in finite nonnegative seconds. *)

val append : t -> time:float -> bid:int -> ask:int -> unit [@@zero_alloc]
(** Once after each {!Hindsight.touch}, with the same quotes, [bid < ask],
    [min_int] for missing bid and [max_int] for missing ask. Checks length,
    not quote identity. O(1) amortised, O(N) space. *)

val horizon : t -> float
val set_horizon : t -> float -> unit [@@zero_alloc]
(** O(N) if changed. Markouts use the last quote at or before fill time
    plus horizon, including ties, only once the clock reaches that time. *)

val length : t -> int
val time : t -> int -> float
val bid : t -> int -> int
val ask : t -> int -> int
val mid : t -> int -> float
(** Read appended events [0 .. length - 1]. Missing either side gives NaN mid. *)

val at : t -> float -> int [@@zero_alloc]
(** Last appended event at or before the given second, -1 if none. O(log(N+1)). *)

type result = Never | Marketable | Filled of { time : float; wait : float; markout : float }
type order = { side : Hindsight.side; price : int; placed : float; result : result }

val probe : t -> ?side:Hindsight.side -> time:float -> price:int -> unit -> order
(** Place after {!at} within the recorded time span. Buy at or below mid,
    sell above. Supply a side to override or when there is no mid.
    Wait in seconds from placement, signed move in ticks (mid minus price
    for buys, price minus mid for sells), NaN if unknown. O(log(N+1)). *)

val blank : int
val pending : int
val raster :
  t -> mode:mode -> start:float -> stop:float -> low:int -> columns:int -> rows:int -> dst:int array -> unit
  [@@zero_alloc]
(** [dst.(y * columns + x)] samples the centre of equal time bin x at
    [low + y], with the default side of {!probe}. Positive dimensions,
    [start < stop], every price valid, at least [columns * rows] slots.
    [blank = -128] outside the day, without a placement mid or without
    a fill. Outcome gives signed half ticks clamped to [-126 .. 126],
    [pending = -127] for a fill without a horizon mid. Wait gives elapsed
    tenths of a second rounded down, capped at 36000 (one hour), including
    fills awaiting a mid. Two {!Hindsight.raster} calls plus O(columns *
    (rows + log(N+1))). Retains scratch for the current column count
    and peak cell count. *)

type stats : mutable_data
val stats : unit -> stats
val share : stats -> float
val mean_wait : stats -> float
val mean_markout : stats -> float
(** Fraction in [0,1], seconds and signed ticks. NaN for empty denominators. *)

val by_distance :
  t -> start:float -> stop:float -> patience:float -> side:Hindsight.side -> dst:stats array -> unit
  [@@zero_alloc]
(** Overwrite distinct accumulators for distances [d = 0 .. Array.length dst - 1]
    behind this side's touch. Uniform placement time on [[start, stop)]
    ([start < stop]) intersected with the recorded span, skipping intervals
    with that side absent or its order price out of range. For each constant
    book interval [[a,b)] clipped to that window, weight by [b-a]. A fill at
    f anywhere in the day counts only on [[max(a,f-patience), b)] if nonempty.
    Patience is finite nonnegative seconds. Average [f-t] on that subset,
    and markout over its part with known horizon mid. Unfilled time near
    the live edge still counts in the denominator. This measures historical
    hypothetical fills, ignoring fees, size and reaction to the order.
    Worst case O(log(N+1) + events in window * (1 + distances * log(N+1))),
    O(log(N+1)) stack. *)
