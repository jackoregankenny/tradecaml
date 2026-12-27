@@ stateless

(** Latest volume-weighted price and population standard deviation from
    an inclusive anchor, in constant space. For session VWAP, anchor at
    the session open. Times are Unix seconds.

    {[
      let v = Vwap.create ~anchor:session_open in
      Vwap.update v tape;
      Md.Trades.prepend tape older;
      Vwap.update v tape;
      Vwap.price v +. 2. *. Vwap.stdev v
    ]} *)

type t : mutable_data

val create : anchor:float -> t
(** O(1). @raise Invalid_argument for a non-finite anchor. *)

val update : t -> Md.Trades.t -> unit [@@zero_alloc]
(** O(1) per new trade on the same tape. After a prepend, replays in
    O(log n + trades from the anchor). Zero sizes have no
    weight. From the anchor on, times, prices and sizes must be finite and
    sizes non-negative, or [Invalid_argument] is raised. As with all sums,
    accumulated weights and weighted squared deviations must fit a float. *)

val rebuild : ?anchor:float -> t -> Md.Trades.t -> unit
(** Call after a tape change, or to move the anchor in either
    direction. Defaults to the current anchor. O(log n + trades from the
    anchor). Same errors as {!create} and {!update}. *)

val volume : t -> float
val price : t -> float
val stdev : t -> float
(** O(1). Volume in trade size units, price and deviation in trade price
    units. Both price and deviation are NaN until volume is positive. *)
