(** Fuzzy matching for palettes and symbol search.

    A query matches a candidate when its characters appear in the candidate
    in order, ignoring ASCII case. Among the ways to place them, the score
    is that of the best one: every matched character earns points, more at
    the start of a word (after a space, [_ - . / :] and the like, at a
    lower-to-upper case change, or where digits begin), more again when it
    follows the previous match directly, and gaps cost. A candidate that
    starts with the whole query gets a further bonus, so it always outranks
    one where the query is scattered.

    {!score} is [[@zero_alloc]] (checked in release builds): a compiled
    query carries its own scratch, a dynamic programme over the stretch of
    the candidate a greedy forward and backward scan leaves possible. A
    candidate longer than any before it grows the scratch once, in an
    assumed slow path.

    {[
      let q = Fuzzy.create () in
      Fuzzy.set_query q "btc";
      Fuzzy.score q "BTCUSDT" > Fuzzy.score q "BATCH";   (* prefix beats scattered *)
      Fuzzy.top q ~k:20 symbols                           (* indices, best first *)
    ]} *)

type t
(** A compiled query and its scratch. Not shared between threads. *)

val create : unit -> t

val set_query : t -> string -> unit
(** Compile a query (allocates; once per keystroke, not per candidate). *)

val query : t -> string

val score : t -> string -> int [@@zero_alloc]
(** [0] when the query isn't a subsequence of the candidate, otherwise a
    positive score (higher is better). The empty query matches everything
    with score [1]. On a match, the matched positions are kept for
    {!pos}. *)

val pos : t -> int -> int [@@zero_alloc]
(** [pos q i]: byte offset in the last matched candidate of the query's
    [i]th character, increasing in [i]. Valid after {!score} returned a
    positive score, for [0 <= i < String.length (query q)]. *)

val positions : t -> int array
(** All of {!pos}, copied: for highlighting. *)

val top : t -> ?n:int -> k:int -> string array -> int array
(** The indices of the [k] best matches among the first [n] (default all)
    entries of a table, best first; ties go to the shorter candidate, then
    the lower index. Scanning the table allocates nothing; only the result
    does. *)
