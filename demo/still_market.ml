open Tradecaml

(* A day earns 0.9 ticks on average, with a standard deviation of 1.5. *)
let result rng =
  let r = sqrt (-2. *. log (1. -. Gen.next rng)) in
  0.9 +. 1.5 *. r *. cos (2. *. Float.pi *. Gen.next rng)

let backtest rng = Float.Array.init 1000 (fun _ -> result rng)

let strategy () =
  let rng = Gen.rng 42l in
  let t = Still.create (backtest rng) in
  t, fun ~after ~loss ->
    let shift = if Still.length t < after then 0. else loss in
    Still.add t (result rng -. shift)

type trial = { t : Still.t; mutable sum : float }

let trial rng = { t = Still.create (backtest rng); sum = 0. }

let check rng a =
  let x = result rng in
  Still.add a.t x;
  a.sum <- a.sum +. x;
  let n = float (Still.length a.t) in
  (* A two-sided 5% test of both averages. We made the results up, so we can
     give it the true deviation. At any one look it's right 95% of the time. *)
  let diff = a.sum /. n -. Float_u.to_float (Still.expected a.t) in
  let ordinary = Float.abs diff >= 1.959963984540054 *. 1.5 *. sqrt (1. /. n +. 0.001) in
  ordinary, Float_u.to_float (Still.chance a.t) <= 0.05
