@@ portable

(** Fuzzy matching for palettes and symbol search.

    {b The rule.} A query matches a candidate when its characters appear in
    the candidate in order, ignoring ASCII case. A placement of them scores:
    - 16 per matched character,
    - +8 for a matched character that starts a word or directly follows the
      previous match,
    - −min(g + 2, 6) for each gap of g unmatched characters between two
      matches,
    and the candidate's score is its best placement's, +32 if it starts
    with the query. Position 0 starts a word, as does an ASCII letter or digit
    after a non-alphanumeric byte, or an ASCII lower-to-upper case change.

    Each character earns at most 24, and a prefix match at least 24m + 32
    for a query of length m. So an exact prefix always outranks a scattered
    match. A gap costs at most 6, less than a word start earns, so for
    ["oc"] the initials of ["overview chart"] (42) beat the adjacent pair
    in ["focus"] (40) however far apart the words are.

    Matching compares bytes, for ASCII names and symbols. A non-ASCII
    query character can match bytes of different characters, and
    positions are byte offsets, which are JS string indices only for
    ASCII.

    {!score} is O(mn) for a candidate of length n, and only over the
    stretch where each character can sit. It is [[@zero_alloc]] (checked
    in release builds): it uses scratch of mn ints kept in the compiled
    query, which grows in an assumed slow path for a candidate longer than
    any before and never shrinks.

    {[
      let q = Fuzzy.create () in
      Fuzzy.set_query q "btc";
      Fuzzy.score q "BTCUSDT" > Fuzzy.score q "BATCH";   (* true *)
      Fuzzy.top q ~k:20 symbols                           (* indices, best first *)
    ]} *)

type t
(** A compiled query and its scratch. *)

val create : unit -> t

val set_query : t -> string -> unit
(** Allocates: once per keystroke, not per candidate. *)

val score : t -> string -> int [@@zero_alloc]
(** [0] for no match, otherwise positive (higher is better). The empty
    query matches everything with [1]. Prefix matches use O(m) time.
    @raise Invalid_argument if a prefix score would exceed [max_int] or
    a non-prefix match needs more than [Sys.max_array_length] cells. *)

val positions : t -> int array
(** The byte offsets the last positive {!score} matched, increasing: for
    highlighting. A fresh copy. *)

val top : t -> k:int -> string array -> int array
(** Indices of the [k] best matches, best first; ties go to the shorter
    candidate, then the lower index. O(n log k) heap updates over the
    table, on top of the scores. The result allocates, and so does a heap
    of 3k ints on the first call with a [k] that large. Nonpositive [k]
    returns no matches. Larger limits are capped at the table length.
    @raise Invalid_argument if the capped heap cannot fit in an array. *)
