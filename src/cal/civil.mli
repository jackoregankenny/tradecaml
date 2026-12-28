@@ stateless portable

(** Civil dates in the proleptic Gregorian calendar, as day numbers.

    A day number is days since 1970-01-01, so day [0] is Thursday
    1 January 1970 and day [-1] is the day before.
    Years -5,000,000 through 5,000,000 inclusive (including year zero)
    keep even intermediate day counts within 32 bits in the browser.
    All functions raise [Invalid_argument] for invalid dates, arguments or
    results outside these bounds, including non-finite times.

    {[
      let friday = Civil.nth_weekday 2024 11 4 3 + 1 in
      let #(y, m, d) = Civil.civil friday in
      assert (y = 2024 && m = 11 && d = 29)
    ]}

    Every function is O(1) and [[@zero_alloc]]. *)

val days : int -> int -> int -> int [@@zero_alloc]
(** [days y m d]: day number of year [y], month [m] (1–12), day [d] (1–31).
    The day must exist. *)

val civil : int -> #(int * int * int) [@@zero_alloc]
(** Year, month and day as an unboxed tuple. *)

val year : int -> int [@@zero_alloc]
val month : int -> int [@@zero_alloc]
val day_of_month : int -> int [@@zero_alloc]
(** Parts of {!civil} without the tuple. *)

val weekday : int -> int [@@zero_alloc]
(** 0 Monday … 6 Sunday. *)

val days_in_month : int -> int -> int [@@zero_alloc]
(** [days_in_month y m]: 28 to 31. *)

val nth_weekday : int -> int -> int -> int -> int [@@zero_alloc]
(** [nth_weekday y m n wd]: day number of the [n]th weekday [wd] (0 Monday)
    of month [m], counting from 1 to 5 (must exist), [n = -1] is the last. *)

val weekday_on_or_after : int -> int -> int [@@zero_alloc]
(** [weekday_on_or_after day wd]: [day] if it falls on [wd], else the first
    such day after it. *)

val seconds_per_day : float

val day_of_time : float# -> int [@@zero_alloc]
(** Day number holding a time in seconds since the epoch (floored, so a
    negative time lands on an earlier day). *)

val time_of_day : int -> float# [@@zero_alloc]
(** Seconds since the epoch at the start of a day. *)
