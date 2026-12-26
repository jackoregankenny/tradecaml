@@ portable

(** Time zones as data: a sorted table of UTC instants at which the offset
    from UTC changes, and the offset from each one on.

    There is no tz database here and nothing reads the OS or JavaScript's
    [Intl]. A zone is built from DST rules ({!of_rules}, how the shipped
    zones are made) or from a transition list the caller supplies
    ({!of_transitions}, e.g. exported from a tz database once, offline).
    Adding a zone is a value in your own code; see the README.

    Times are float seconds since the Unix epoch, as everywhere in the
    chart. Offsets are int seconds east of UTC (New York in winter is
    [-18000]). A local time is UTC seconds plus the offset: the same float
    scale, read as a wall clock, so {!Civil.day_of_time} of a local time is
    the local date.

    {[
      assert (Zone.offset_at Zone.new_york #0. = -18000)
    ]}

    Tables are immutable. Domains may share a zone, including the shipped
    values. The one mutable search hint is atomic and rechecked on use. *)

type t : sync_data

val name : t -> string [@@zero_alloc]
(** O(1). *)

(** {2 Queries}

    All [[@zero_alloc]]. [offset_at] remembers the interval of its last
    answer, so queries in that interval are O(1); a jump elsewhere is a binary search,
    O(log n) in the number of transitions (about 260 for a rule-built zone
    over 1970–2100). Floats cross as [float#], so a call that isn't inlined
    boxes nothing. *)

val offset_at : t -> float# -> int [@@zero_alloc]
(** Offset in effect at a UTC instant. Before the first transition it is
    the initial offset; after the last, the last one. NaN gives the
    initial offset. Infinities give the limiting offsets. Conversions
    preserve non-finite times and neither predicate holds for them. *)

val to_local : t -> float# -> float# [@@zero_alloc]
(** UTC to local: [u + offset_at u]. *)

val of_local : t -> float# -> float# [@@zero_alloc]
(** Local to UTC. A local time that happens twice (the repeated hour when
    clocks go back) gives the earlier instant. One that never happens (the
    hour skipped when clocks go forward) is read with the offset from
    before the change, so 02:30 on a New York spring-forward day gives
    07:30 UTC, which is 03:30 EDT: wall times in a gap move forward by the
    gap, as most calendar software does. *)

val boundary : t -> float# -> float# [@@zero_alloc]
(** Like {!of_local}, but all skipped times map to the transition itself
    so interval endpoints stay ordered. *)

val is_repeated : t -> float# -> bool [@@zero_alloc]
(** The local time happens twice. *)

val is_skipped : t -> float# -> bool [@@zero_alloc]
(** The local time never happens. *)

(** {2 Building zones} *)

val fixed : name:string -> int -> t
(** A constant offset within ±18 hours (else [Invalid_argument]), e.g. [fixed ~name:"UTC+3" 10800]. O(1). *)

val utc : t

val of_transitions : name:string -> initial:int -> (float * int) array -> t
(** [of_transitions ~name ~initial ts]: offset [initial] until the first
    instant of [ts], then each [(instant, offset)] from its instant on.
    Instants must be finite, increasing and more than two days apart, and
    offsets within ±18 hours; otherwise [Invalid_argument]. The two-day gap
    bounds {!of_local} to two candidate offsets. O(n). *)

val transitions : t -> (float * int) array
(** The table, without the initial offset; for tests and export. O(n). *)

val initial : t -> int [@@zero_alloc]
(** Offset before any transitions. O(1). *)

(** {3 From rules}

    A rule-built zone is a list of eras. Each era has a standard offset
    and optionally a DST rule: the amount saved and the days and times it
    starts and ends. Eras are expanded year by year into a transition table
    at construction, so queries never see the rules. *)

type day =
  | Day of int  (** A fixed day of the month. *)
  | Nth of int * int  (** [Nth (n, wd)]: the [n]th weekday [wd] (0 Monday), [n = -1] the last. *)
  | On_or_after of int * int  (** [On_or_after (d, wd)]: the first weekday [wd] on or after day [d]. *)

type clock =
  | Wall  (** Local time as the clock shows it just before the change. *)
  | Standard  (** Local standard time. *)
  | Utc

type change = { month : int; day : day; at : int; clock : clock }
(** [at] in seconds after midnight on [clock], 0–86399. *)

type dst = { save : int; starts : change; ends : change }

type era = { from_year : int; std : int; dst : dst option }
(** Applies from 1 January of [from_year] (local time) to the next era's
    first year. Southern-hemisphere rules, whose DST ends early in the year
    and starts late, need nothing special. *)

val of_rules : name:string -> ?until:int -> era list -> t
(** Expand [eras] (in increasing [from_year]) from the first era's year up
    to, not including, [until] (default 2100); after that the last offset
    holds. Before the first year the offset is the first era's on 1
    January of that year. [Invalid_argument] on an empty or unsorted list,
    or rules that produce transitions two days apart or closer.
    Civil dates and weekdays must be valid, [save] a nonzero number of
    seconds, all resulting offsets within ±18 hours. Changes must occur
    in year order in UTC. Invalid rules raise [Invalid_argument].
    O(years). *)

(** {2 Shipped zones}

    Built from rules, valid from the year given (earlier dates get that
    year's January offset) through 2099. Rule changes after this release need
    a new era in your own code, exactly as for a zone not shipped here. *)

val new_york : t
(** US Eastern, from 1987: first Sunday of April to last of October until
    2006; second Sunday of March to first of November from 2007; 02:00 wall. *)

val chicago : t
(** US Central, the same rules as {!new_york}. *)

val london : t
(** UK, from 1996: last Sunday of March to last of October at 01:00 UTC. *)

val frankfurt : t
(** Central European, from 1996, the EU rule as {!london}. *)

val tokyo : t
(** UTC+9 from 1952. *)

val hong_kong : t
(** UTC+8 from 1980. *)

val sydney : t
(** Australian Eastern, from 2008: first Sunday of October 02:00 standard
    to first Sunday of April 03:00 wall. *)

val shipped : t list
(** Every zone above and {!utc}, for pickers. *)

val find : string -> t option [@@zero_alloc]
(** Linear search by name: ["America/New_York"], ["America/Chicago"],
    ["Europe/London"], ["Europe/Berlin"], ["Asia/Tokyo"],
    ["Asia/Hong_Kong"], ["Australia/Sydney"] or ["UTC"]. *)
