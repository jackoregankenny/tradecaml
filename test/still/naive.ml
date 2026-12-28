(* Count earlier rows, never sort. Put each live observation among
   backtest observations after shifting, among live ones as recorded.
   Equal results share the middle of their places. *)
let count data n keep =
  let total = ref 0 in
  for i = 0 to n - 1 do if keep data.(i) then incr total done;
  !total

let below data n x = count data n (fun v -> v < x)
let upto data n x = count data n (fun v -> v <= x)

let score back live =
  let places = Array.mapi (fun i x -> below live i x + upto live i x) live in
  fun i place -> 1. -. (float (places.(i) + place) +. 1.) /. float (Array.length back + i + 1)

let exact back live =
  let m = Array.length back and score = score back live in
  fun gap i -> let x = live.(i) -. gap in score i (below back m x + upto back m x)

(* The least the worse bets and the better bets could each see. *)
let careful back live =
  let m = Array.length back and score = score back live in
  let slack gap i =
    if Float.is_finite gap then 0x1p-50 *. abs_float live.(i) +. 0x1p-50 *. abs_float gap else 0. in
  (fun gap i -> score i (2 * upto back m (live.(i) -. gap +. slack gap i))),
  (fun gap i -> score i (2 * below back m (live.(i) -. gap -. slack gap i)))

let stakes = Array.init 16 (fun j -> (if j < 8 then 0.9 else -0.9) *. 0.5 ** float (j mod 8))

let monitor z n =
  let held i = log 50. /. log (50. +. float i) in
  let first = Array.make 16 1. and late = Array.make 16 0. in
  let run = Array.make 16 1. and start = Array.make 16 0 in
  let peak = ref 1. and from = ref 0 and worse = ref true in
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
    let money = (!total /. 16. +. held (i + 1)) /. 2. in
    if x <> 0. && money > !peak then begin
      let winner = ref 0 in
      Array.iteri (fun j v -> if v > run.(!winner) then winner := j) run;
      peak := money; from := start.(!winner); worse := stakes.(!winner) > 0.
    end
  done;
  1. /. !peak, !from, !worse

(* What the bets on a fall and on a rise have each made. *)
let money (low, high) n gap =
  let half z b =
    let pots = Array.make 8 1. in
    for i = 0 to n - 1 do
      let x = z gap i in
      for j = 0 to 7 do pots.(j) <- pots.(j) *. (1. +. stakes.(b + j) *. x) done
    done;
    Array.fold_left ( +. ) 0. pots /. 16.
  in
  half low 0, half high 8

let wait back fall =
  let m = Array.length back in
  let growth b =
    Array.fold_left (fun total x ->
        let y = x -. fall in
        let place = below back m y + upto back m y in
        total +. log1p (b *. (1. -. (float place +. 1.) /. (float m +. 1.)))) (-3.7) back
  in
  let best = Array.fold_left Float.max 0. (Array.map growth stakes) in
  if best = 0. then max_int else int_of_float (ceil (log 320. *. float m /. best))
