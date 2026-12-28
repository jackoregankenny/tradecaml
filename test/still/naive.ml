(* Count earlier rows, never sort. Put each live observation among
   backtest observations after shifting, among live ones as recorded. *)
let coin i =
  let mix x bits = Int32.logxor x (Int32.shift_right_logical x bits) in
  let a = Int32.mul (mix (Int32.of_int (i + 1)) 16) 0x85ebca6bl in
  Int32.to_int (mix (Int32.mul (mix a 13) 0xc2b2ae35l) 16)

let count data n offset x tie =
  let rank = ref 0 in
  for i = 0 to n - 1 do
    if data.(i) < x || (data.(i) = x && coin (offset + i) < tie) then incr rank
  done;
  !rank

let scores back live n =
  let m = Array.length back in
  let ties = Array.init n (fun i -> coin (m + i)) in
  let ranks = Array.init n (fun i -> count live i m live.(i) ties.(i)) in
  fun g i ->
    let rank = ranks.(i) + count back m 0 (live.(i) -. g) ties.(i) in
    1. -. (2. *. float rank +. 1.) /. float (m + i + 1)

let stakes = Array.init 16 (fun j -> (if j < 8 then 0.9 else -0.9) *. 0.5 ** float (j mod 8))

let monitor z n =
  let held i = log 50. /. log (50. +. float i) in
  let first = Array.make 16 1. and late = Array.make 16 0. in
  let run = Array.make 16 1. and start = Array.make 16 0 and peak = ref 1. in
  for i = 0 to n - 1 do
    let x = z 0. i in
    let total = ref 0. in
    Array.iteri (fun j b ->
        let factor = 1. +. b *. x in
        first.(j) <- first.(j) *. factor;
        late.(j) <- (late.(j) +. (held i -. held (i + 1))) *. factor;
        total := !total +. first.(j) +. late.(j);
        if run.(j) <= 1. then start.(j) <- i;
        run.(j) <- Float.max run.(j) 1. *. factor) stakes;
    peak := Float.max !peak ((!total /. 16. +. held (i + 1)) /. 2.)
  done;
  let winner = ref 0 in
  Array.iteri (fun j v -> if v > run.(!winner) then winner := j) run;
  1. /. !peak, start.(!winner), stakes.(!winner) > 0.

let money z n gap =
  let pots = Array.make 16 1. in
  for i = 0 to n - 1 do
    let x = z gap i in
    Array.iteri (fun j b -> pots.(j) <- pots.(j) *. (1. +. b *. x)) stakes
  done;
  let half k =
    let sum = ref 0. in
    for j = k to k + 7 do sum := !sum +. pots.(j) done;
    !sum /. 16.
  in
  half 0, half 8

let wait back fall =
  let m = Array.length back in
  let growth b =
    let mean x =
      let y = x -. fall in
      let lo = Array.fold_left (fun n v -> n + Bool.to_int (v < y)) 0 back in
      let hi = Array.fold_left (fun n v -> n + Bool.to_int (v <= y)) 0 back in
      let sum = ref 0. in
      for rank = lo to hi do
        let z = 1. -. (2. *. float rank +. 1.) /. (float m +. 1.) in
        sum := !sum +. log1p (b *. z)
      done;
      !sum /. float (hi - lo + 1)
    in
    Array.fold_left (fun total x -> total +. mean x) (-3.7) back
  in
  let best = Array.fold_left Float.max 0. (Array.map growth stakes) in
  if best = 0. then max_int else int_of_float (ceil (log 320. *. float m /. best))
