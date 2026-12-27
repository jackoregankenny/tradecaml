@@ portable

(** Reconnect delays: exponential backoff with jitter and a cap.

    A pure function of the attempt number and a random number the caller
    supplies, and {!at} of a time the caller supplies too, so a test can
    drive it with fixed values and no network or clock.

    Attempt [0] is the first retry after a failure. Its delay before
    jitter is [base]; each attempt multiplies it by [factor], up to [cap].
    Jitter then takes off up to a [jitter] fraction of it, so many clients
    dropped at once don't reconnect in step:

    {[ d = min cap (base * factor ** attempt)
       delay = d * (1 - jitter * rand)        (* rand in [0, 1) *) ]}

    [jitter = 1] is "full jitter" (anywhere in [\[0, d\]]); [0] is none.
    Times are float seconds. Every function is O(1).

    {[
      let p = Retry.policy ~jitter:0.5 () in
      Retry.at p ~attempt:2 ~now:10. ~rand:0.5 (* 11.5 *)
    ]} *)

type policy = private {
  base : float;  (** first delay, seconds *)
  cap : float;  (** largest delay, seconds *)
  factor : float;  (** growth per attempt, at least 1 *)
  jitter : float;  (** fraction of the delay that is random, in [\[0, 1\]] *)
  max_attempts : int;  (** retries before giving up; [max_int] never gives up *)
}

val policy : ?base:float -> ?cap:float -> ?factor:float -> ?jitter:float -> ?max_attempts:int -> unit -> policy
(** Defaults: [base] 0.5 s, [cap] 30 s, [factor] 2, [jitter] 0.5,
    [max_attempts] [max_int].
    @raise Invalid_argument unless [0 < base <= cap], both finite,
    finite [factor >= 1], [jitter] in [\[0, 1\]] and [max_attempts >= 0]. *)

val default : policy

val delay : policy -> attempt:int -> rand:float -> float
(** Seconds to wait before retry [attempt]. Always in
    [\[(1 - jitter) * d, d\]] with [d] as above, up to float rounding, and
    never above [cap].
    [rand] is clamped to [\[0, 1\]] (NaN becomes 0); a negative [attempt] counts as 0. *)

val at : policy -> attempt:int -> now:float -> rand:float -> float
(** [now + delay]: when to retry. Ordinary float addition propagates
    non-finite times and can overflow to infinity. *)

val give_up : policy -> attempt:int -> bool [@@zero_alloc]
(** No retry when [attempt >= max_attempts], except that [max_int] as
    the limit means unlimited. Negative attempts count as 0. *)
