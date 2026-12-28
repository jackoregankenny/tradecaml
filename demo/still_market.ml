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

type trial = {
  t : Still.t;
  variance : float;
  mutable sum : float;
  mutable squares : float;
}

let trial rng =
  let past = backtest rng in
  let t = Still.create past in
  let mean = Float_u.to_float (Still.expected t) in
  let ss = Float.Array.fold_left (fun s x -> s +. (x -. mean) ** 2.) 0. past in
  { t; variance = ss /. 999. /. 1000.; sum = 0.; squares = 0. }

let check rng a =
  let x = result rng in
  Still.add a.t x;
  a.sum <- a.sum +. x;
  a.squares <- a.squares +. x *. x;
  let n = float (Still.length a.t) in
  (* Two-sided 5% z test. Both averages have sampling error. *)
  let ordinary =
    n >= 10. &&
    let mean = a.sum /. n in
    let variance = (a.squares /. n -. mean *. mean) /. (n -. 1.) in
    let diff = mean -. Float_u.to_float (Still.expected a.t) in
    Float.abs diff >= 1.959963984540054 *. sqrt (variance +. a.variance)
  in
  ordinary, Float_u.to_float (Still.chance a.t) <= 0.05
