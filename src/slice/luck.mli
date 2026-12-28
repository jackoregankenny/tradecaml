@@ portable

(** How often would luck look this good?

    Try enough charts and you will find a bad hour, a bad symbol, a bad
    spread, even if none of it means anything. So go looking in data where
    nothing can mean anything. Each round slides the outcomes along against
    the rest of the table, to disturb the link between the two while keeping
    runs of good and bad trades together, and then hunts for the most unusual
    selection it can find. If it often finds one as unusual as yours, yours
    may well be luck.

    {[
      Charts.select charts ~chart:0 ~first:2 ~last:4;
      let luck = Luck.create charts in
      while Luck.rounds luck < 199 do Luck.run luck ~rows:100_000 done;
      Float_u.to_float (Luck.chance luck)   (* 0.31: nothing to see here *)
    ]}

    No round ever finishes with nothing selected or an empty table, so check
    before you wait for one.

    The hunt takes the best range of bars in any one chart. If you have
    selections in several charts, it then takes the best range of what is
    left in another, up to as many charts as you have used. Someone who
    tries more combinations than that can still fool it. Rows must have been
    added in time order. *)

type t : mutable_data

val create : ?least:int -> Charts.t -> t
(** Nothing run yet. Selections of fewer than [least] rows (default 30, at
    least 2) are neither hunted nor judged. O(total bars).
    @raise Invalid_argument if [least < 2]. *)

val run : t -> rows:int -> unit [@@zero_alloc]
(** Read up to [rows] more rows, then return. Call it again to carry on, in
    an idle moment of a page for example. A round reads every row once for
    each chart with a selection, stopping early if no range improves
    the score. Selecting in more or fewer charts, or adding
    rows, starts again from round 0. Moving a selection doesn't. Does nothing
    if nothing is selected, [rows <= 0] or the round buffer has reached
    [Sys.max_floatarray_length] scores. O(charts) per row, plus
    O(sum of squared chart widths) to try the ranges after each pass.
    Keeps one float per finished round, growing the buffer as needed.
    [n] rows can slide [n - 1] ways, so more rounds than that repeat some. *)

val rounds : t -> int
(** Rounds finished, for the number of charts now in use. At most
    [Sys.max_floatarray_length]. O(charts), plus O(total bars) on reset. *)

val score : t -> float# [@@zero_alloc]
(** How unusual the rows you kept are: the distance of their average from the
    average of all rows, in standard errors. NaN if nothing is selected,
    or fewer than [least] rows are kept. 0 if all rows are. O(charts). *)

val chance : t -> float# [@@zero_alloc]
(** The share of rounds that found something at least as unusual, counting
    yours as one of them: with 199 rounds the smallest answer is 0.005. NaN
    when {!score} is, or before the first round. O(charts + rounds),
    plus O(total bars) on reset. *)

(**/**)

(* For tests. The best score of a finished round, unchecked. *)
val found : t -> int -> float
