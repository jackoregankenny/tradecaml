@@ portable

(** Exchange calendars. A session is one uninterrupted interval, including
    its open and excluding its close. A split day has two sessions with the
    same trade date. Lunch belongs to neither.

    All query times and results are UTC Unix seconds. Trade dates are
    {!Civil} day numbers, including for overnight sessions.

    {[
      let monday = Civil.days 2024 3 11 in
      assert (Calendar.trade_date Calendar.cme_globex (Civil.time_of_day monday) = monday)
    ]} *)

type t : sync_data

type hours = { weekday : int; intervals : (int * int) list }
(** Monday 0 through Sunday 6. Each pair is (open, close) in whole wall
    seconds relative to midnight starting the trade date. Both endpoints
    lie in [-86400] to [86400]. For example, [(-25200, 57600)] runs from
    17:00 the evening before to 16:00 on the trade date. *)

type exception_day = Closed | Hours of (int * int) list
(** Replaces all the intervals of one trade date, including its evening
    before. [Hours []] is equivalent to [Closed]. *)

val create : name:string -> zone:Zone.t -> week:hours list -> ?exceptions:(int * exception_day) list -> unit -> t
(** O(w + e log e + h) for w weekly intervals, e exceptions and h replacement
    intervals. Omitted weekdays are closed. Lists of intervals must be in
    order, nonempty per interval and disjoint, including across trade dates.
    Touching sessions remain distinct. {!Zone.boundary} resolves each
    endpoint separately, choosing the first occurrence of repeated times
    and clamping skipped times to the jump. Empty results disappear.
    @raise Invalid_argument for invalid dates, weekdays or intervals,
    duplicate weekdays or exception dates, or overlapping hours. *)

val with_exceptions : t -> (int * exception_day) list -> t
(** A new calendar with these dates overriding even existing exceptions.
    Same checks and cost as {!create} on the combined input. *)

val name : t -> string [@@zero_alloc]
val zone : t -> Zone.t [@@zero_alloc]
(** O(1). *)

type session = #{ opens : float#; closes : float#; date : int }
(** Missing session has two NaNs and [date = min_int]. *)

(** {2 Queries}

    All use the same search. O(1) to locate the cached range between
    exceptions, O(log e) on a miss. Then linear in days and intervals
    examined, with a zone lookup per endpoint (see {!Zone.offset_at}).
    An empty week jumps straight to the next exception. Non-finite times
    and UTC days outside {!Civil}'s range give the missing result. *)

val session_of : t -> float# -> session [@@zero_alloc]
(** The session containing the instant, or the missing session. *)

val is_open : t -> float# -> bool [@@zero_alloc]
(** Whether the instant belongs to any session. *)

val trade_date : t -> float# -> int [@@zero_alloc]
(** The containing session's trade date or [min_int] when closed. *)

val next_open : t -> float# -> float# [@@zero_alloc]
val next_close : t -> float# -> float# [@@zero_alloc]
(** First respective boundary strictly after the instant, or NaN if none
    within the supported trade dates. *)

(** {2 Examples}

    These weekly schedules continue outside the years covered by zone
    rules and holidays. Use {!with_exceptions} for special closures. *)

val us_equities : t
(** Weekdays 09:30–16:00 New York, with recurring NYSE holidays and 13:00
    closes generated for 2020–2099. Future dates project current rules.
    No unscheduled closures, including days of mourning and storms. *)

val cme_globex : t
(** Monday–Friday trade dates, 17:00 previous day to 16:00 Chicago.
    Weekly template only. Product-specific holidays are caller data. *)

val always_open : t
(** One session per UTC day. *)
