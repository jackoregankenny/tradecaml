(* A policy has finite 0 < base <= cap, finite factor >= 1, jitter
   in [0,1] and a nonnegative retry limit. Only [policy] constructs one.
   The random input is clamped before multiplying, so jitter can only
   shorten a finite capped delay. *)

type policy = { base : float; cap : float; factor : float; jitter : float; max_attempts : int }

let policy ?(base = 0.5) ?(cap = 30.) ?(factor = 2.) ?(jitter = 0.5) ?(max_attempts = max_int) () =
  if not (base > 0. && base <= cap && Float.is_finite cap && factor >= 1. && Float.is_finite factor
          && jitter >= 0. && jitter <= 1. && max_attempts >= 0) then
    invalid_arg "Retry.policy: out of range";
  { base; cap; factor; jitter; max_attempts }

let default = policy ()

let[@inline] delay p ~attempt ~rand =
  let n = float_of_int (Int.max 0 attempt) in
  let power = p.factor ** n in
  (* The power alone can overflow even when a tiny base keeps the
     product below the cap. Split it in thirds in that case: even
     max_float / min_subnormal needs fewer than 2100 binary digits. *)
  let raw =
    if Float.is_finite power then p.base *. power
    else
      let third = p.factor ** (n /. 3.) in
      p.base *. third *. third *. third
  in
  let r = if rand > 1. then 1. else if rand >= 0. then rand else 0. in
  Float.min p.cap raw *. (1. -. (p.jitter *. r))

let[@inline] at p ~attempt ~now ~rand = now +. delay p ~attempt ~rand
let[@zero_alloc] give_up p ~attempt = p.max_attempts <> max_int && Int.max 0 attempt >= p.max_attempts
