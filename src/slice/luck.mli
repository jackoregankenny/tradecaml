@@ portable

(** How often would luck look this good?

    Try enough charts and you will find a bad hour, a bad symbol, a bad
    spread, even if none of it means anything. So go looking in data where
    nothing can mean anything. Each round slides the outcomes along against
    the rest of the table, which breaks every link between the two but keeps
    runs of good and bad trades together, and then hunts for the most unusual
    selection it can find. If it often finds one as unusual as yours, yours
    may well be luck.

    {[
      let luck = Luck.create charts in
      while Luck.rounds luck < 200 do Luck.run luck ~rows:100_000 done;
      Float_u.to_float (Luck.chance luck)   (* 0.31: nothing to see here *)
    ]}

    The hunt takes the best range of bars in any one chart. If you have
    selections in several charts, it then takes the best range of what is
    left in another, up to as many charts as you have used. Someone who
    tries more combinations than that can still fool it. Rows must have been
    added in time order. *)

type t : mutable_data

val create : ?least:int -> Charts.t -> t
(** Nothing run yet. Selections of fewer than [least] rows (default 30, at
    least 2) are neither hunted nor judged. *)

val run : t -> rows:int -> unit
(** Read up to [rows] more rows, then return. Call it again to carry on, in
    an idle moment of a page for example. A round reads every row once for
    each chart with a selection. Selecting in more or fewer charts, or adding
    rows, starts again from round 0. Moving a selection doesn't. Does nothing
    if nothing is selected. *)

val rounds : t -> int
(** Rounds finished, for the number of charts now in use. *)

val score : t -> float#
(** How unusual the rows you kept are: the distance of their average from the
    average of all rows, in standard errors. NaN if nothing is selected,
    or fewer than [least] rows are kept. 0 if all rows are. *)

val chance : t -> float#
(** The share of rounds that found something at least as unusual, counting
    yours as one of them: with 199 rounds the smallest answer is 0.005. NaN
    when {!score} is, or before the first round. *)
