@@ portable

(** Does a strategy still do what it did in the backtest?

    {[
      let t = Still.create (Float.Array.of_list [1.; -2.; 3.]) in
      Still.add t (-1.);
      assert (Still.length t = 1)
    ]}

    Use profit per day, in the same units throughout. Use longer periods
    if one day tells you about the next. Under no change, every ordering
    of all the results together must be equally likely. The odds below
    include the luck of the backtest. They are proved for results that all
    differ. Equal ones share the middle of their places, so a day that
    looks like every other says nothing. We have no proof for those, but
    the odds held in every simulation we ran.

    Live rows count from zero. The combined count is limited to 2{^30} - 1,
    subject to array limits and memory.
    Only growth allocates on adding a row. *)

type t : mutable_data

val create : Float.Array.t -> t
(** Copy and sort the [m] backtest results. O(m log m).
    @raise Invalid_argument for an empty or oversized backtest or a non-finite result. *)

val add : t -> float -> unit [@@zero_alloc]
(** Record the next live result. With [n] live rows, amortised
    O(log{^2} n + log m) for a fixed number of bets and gap candidates.
    One row can cost O(n log m) to replay earlier bets on a new grid.
    O(m + n) space in all.
    @raise Invalid_argument without changing anything for a non-finite result or a full history. *)

val expected : t -> float# [@@zero_alloc]
(** The average backtest result: what to expect of each live one if
    nothing changed. O(1). *)

val length : t -> int
(** Number of live results. O(1). *)

val result : t -> int -> float# [@@zero_alloc]
(** Live result at this row. O(1).
    @raise Invalid_argument for a row outside [0 .. length - 1]. *)

val chance : t -> float# [@@zero_alloc]
(** Starts at 1 and can only fall. With no change, the chance of {e ever}
    seeing 0.05 or less is at most 5%, however often you look. Likewise
    for any threshold from 0 to 1. O(1). *)

val chance_at : t -> int -> float# [@@zero_alloc]
(** {!chance} just after this row. O(1).
    @raise Invalid_argument for a row outside [0 .. length - 1]. *)

type change = #{ from : int; worse : bool }

val change : t -> change [@@zero_alloc]
(** Best guess at the start row and direction of the change behind
    {!chance}: what the strongest evidence so far pointed to. It makes a
    guess even if {!chance} is large. While that is 1, [from] is 0 and
    [worse] true. O(1). *)

type gap = #{ low : float#; high : float# }

val gap : t -> gap [@@zero_alloc]
(** Live minus backtest, per result. If the only change is a constant
    shift from the first live row, these bounds cover it at every look
    together with at least 95% confidence. Rounded outwards, and shifts
    that rounding can't tell apart are kept. A shift so large that it
    rounds live results into each other isn't covered. Either end can be
    infinite. Both are at first. Both are [nan] in the rare case that no
    constant shift fits. O(1). *)

val gap_at : t -> int -> gap [@@zero_alloc]
(** {!gap} just after this row, including its rounding then. O(1).
    @raise Invalid_argument for a row outside [0 .. length - 1]. *)

val wait : t -> worse:float -> int
(** Rough guide to the number of live results needed to reach 0.05
    half the time if each result is lower by [worse] from day one.
    Uses only the backtest. [max_int] means there is no estimate. A fall
    may never show if it is small and the backtest short. O(m).
    @raise Invalid_argument unless [worse] is positive and finite. *)
