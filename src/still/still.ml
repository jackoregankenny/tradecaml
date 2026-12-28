(* Rows [0,length) are written in every history column. Each set bit of
   length stands for a sorted run of that many rows in [order], largest
   run first. Equal values are ordered by a permutation of their original
   row numbers, counting the backtest first. [ranks] saves each row's
   position among live rows at insertion, so replay needs no new sort.

   Gap bets run from day one, even after moving the grid. Slots 0 and
   [last] always bet on the two extreme ranks in the backtest. Between
   them, slots increase in gap and therefore decrease in rank. *)

module A = Float.Array
let box = Float_u.to_float
let unbox = Float_u.of_float
let limit = Int.min 2_147_483_647 (Int.min Sys.max_array_length Sys.max_floatarray_length)
let last = 130
let[@inline] stake j = 0.9 /. float (1 lsl j)

type change = #{ from : int; worse : bool }
type gap = #{ low : float#; high : float# }

type t = {
  back : A.t;
  expected : float#;
  ties : int array;
  mutable length : int;
  mutable live : A.t;
  mutable order : int array;
  mutable scratch : int array;
  mutable ranks : int array;
  mutable chances : A.t;
  mutable lows : A.t;
  mutable highs : A.t;
  money : A.t;
  runs : A.t;
  powers : int array;
  starts : int array;
  mutable best : int;
  mutable reserve : float#;
  mutable smallest : float#;
  mutable largest : float#;
  grid : A.t;
  bets : A.t;
  better : A.t;
  worse : A.t;
  mutable replayed : int;
}

(* MurmurHash3 finalizer. Odd multipliers and xor shifts are invertible,
   so even an entirely flat history has a strict order. *)
let coin i =
  let open Int32 in
  let x = of_int (i + 1) in
  let x = mul (logxor x (shift_right_logical x 16)) 0x85ebca6bl in
  let x = mul (logxor x (shift_right_logical x 13)) 0xc2b2ae35l in
  to_int (logxor x (shift_right_logical x 16))

let create a =
  let m = A.length a in
  if m = 0 || m > limit then invalid_arg "Still.create: bad backtest length";
  A.iter (fun x -> if not (Float.is_finite x) then invalid_arg "Still.create: non-finite result") a;
  let rows = Array.init m Fun.id in
  Array.sort (fun i j ->
      let c = Float.compare (A.get a i) (A.get a j) in
      if c = 0 then Int.compare (coin i) (coin j) else c) rows;
  let back = A.init m (fun i -> A.get a rows.(i)) in
  (* Divide first, or a few huge results could overflow the sum. Rounding
     mustn't push the average past the smallest or largest result either. *)
  let average = A.fold_left (fun sum x -> sum +. x /. float m) 0. a in
  let expected = Float.max (A.get back 0) (Float.min (A.get back (m - 1)) average) in
  let empty = A.create 0 in
  { back; expected = unbox expected;
    ties = Array.map coin rows;
    length = 0; live = empty; order = [||]; scratch = [||]; ranks = [||];
    chances = empty; lows = empty; highs = empty;
    money = A.make 16 (0.5 /. 16.); runs = A.make 16 1.; powers = Array.make 16 0;
    starts = Array.make 16 0;
    best = 0; reserve = #0.5; smallest = unbox infinity; largest = unbox neg_infinity;
    grid = A.make (last + 1) 0.; bets = A.make ((last + 1) * 16) (1. /. 16.);
    better = A.create (last + 1); worse = A.create (last + 1); replayed = 0 }

let expected t = t.expected
let length t = t.length

let grow t i =
  if i = A.length t.live then begin
    let n = if i / 2 + 8 >= limit - i then limit else Grow.next ~have:i ~need:(i + 1) in
    t.live <- Grow.floats_keep t.live i n;
    t.chances <- Grow.floats_keep t.chances i n;
    t.lows <- Grow.floats_keep t.lows i n;
    t.highs <- Grow.floats_keep t.highs i n;
    t.order <- Grow.ints_keep t.order n ~fill:0;
    t.ranks <- Grow.ints_keep t.ranks n ~fill:0;
    t.scratch <- Grow.ints n
  end

let[@inline] before t a b =
  let x = A.get t.live a and y = A.get t.live b in
  x < y || (x = y && coin (A.length t.back + a) < coin (A.length t.back + b))

let merge t first mid stop =
  let a = ref first and b = ref mid in
  for k = first to stop - 1 do
    if !b = stop || (!a < mid && before t t.order.(!a) t.order.(!b)) then begin
      t.scratch.(k) <- t.order.(!a);
      incr a
    end else begin
      t.scratch.(k) <- t.order.(!b);
      incr b
    end
  done;
  Grow.blit_ints t.scratch first t.order first (stop - first)

let insert t i =
  let stop = ref i and rank = ref 0 in
  while !stop > 0 do
    let first = !stop land (!stop - 1) in
    let lo = ref first and hi = ref !stop in
    while !lo < !hi do
      let mid = !lo + ((!hi - !lo) lsr 1) in
      if before t t.order.(mid) i then lo := mid + 1 else hi := mid
    done;
    rank := !rank + (!lo - first);
    stop := first
  done;
  t.ranks.(i) <- !rank;
  t.order.(i) <- i;
  let size = ref 1 in
  while i land !size <> 0 do
    merge t (i + 1 - 2 * !size) (i + 1 - !size) (i + 1);
    size := 2 * !size
  done

(* When gaps increase, start at the previous rank and double the
   search distance until the new rank is bracketed. *)
let back_rank t x tie stop =
  let lo = ref 0 and hi = ref stop and step = ref 1 in
  while !hi > 0 && !lo = 0 do
    let j = Int.max 0 (!hi - !step) in
    let y = A.get t.back j in
    if y < box x || (y = box x && t.ties.(j) < tie) then lo := j + 1
    else begin
      hi := j;
      step := if !step > !hi / 2 then !hi else 2 * !step
    end
  done;
  while !lo < !hi do
    let j = !lo + ((!hi - !lo) lsr 1) in
    let y = A.get t.back j in
    if y < box x || (y = box x && t.ties.(j) < tie) then lo := j + 1 else hi := j
  done;
  !lo

let[@inline] score t i rank =
  let n = A.length t.back + i + 1 in
  unbox (1. -. 2. *. (float (t.ranks.(i) + rank) +. 0.5) /. float n)

(* Discard windfalls before the next multiplication or sum can overflow.
   Losing money (including underflow to zero) can only weaken evidence. *)
let[@inline] cap x = if x > 1e300 then 1e300 else x

let[@zero_alloc] chance t = if t.length = 0 then #1. else unbox (A.get t.chances (t.length - 1))
let[@zero_alloc] change t = #{ from = t.starts.(t.best); worse = t.best < 8 }

(* Keep the winning run comparable even after a bet hits the money cap.
   Its score is runs[j] times 2^(512 * powers[j]), with runs[j] in
   [1,2^512) whenever the exponent is positive. *)
let track t i j factor =
  let run = A.get t.runs j in
  if t.powers.(j) = 0 && run <= 1. then t.starts.(j) <- i;
  let next = Float.max 1. run *. box factor in
  if next >= 0x1p512 then begin
    t.powers.(j) <- t.powers.(j) + 1;
    A.set t.runs j (next *. 0x1p-512)
  end else if next < 1. && t.powers.(j) > 0 then begin
    t.powers.(j) <- t.powers.(j) - 1;
    A.set t.runs j (next *. 0x1p512)
  end else A.set t.runs j next;
  if t.powers.(j) > t.powers.(t.best)
     || (t.powers.(j) = t.powers.(t.best) && A.get t.runs j > A.get t.runs t.best)
  then t.best <- j

let update t i tie =
  let rank = back_rank t (unbox (A.get t.live i)) tie (A.length t.back) in
  let z = box (score t i rank) in
  let left = 0.5 *. log 50. /. log (float i +. 51.) in
  let release = (box t.reserve -. left) /. 16. in
  t.reserve <- unbox left;
  let total = ref left in
  t.best <- 0;
  for j = 0 to 15 do
    let b = stake (j land 7) in
    let factor = 1. +. (if j < 8 then b else -.b) *. z in
    let bet = cap ((A.get t.money j +. release) *. factor) in
    A.set t.money j bet;
    total := !total +. bet;
    track t i j (unbox factor)
  done;
  A.set t.chances i (Float.min (box (chance t)) (1. /. !total))

let bet t i k rank =
  let z = box (score t i rank) in
  let worse = ref 0. and better = ref 0. in
  for j = 0 to 7 do
    let d = stake j *. z and p = 16 * k + 2 * j in
    let a = cap (A.get t.bets p *. (1. +. d)) and b = cap (A.get t.bets (p + 1) *. (1. -. d)) in
    A.set t.bets p a;
    A.set t.bets (p + 1) b;
    worse := !worse +. a;
    better := !better +. b
  done;
  A.set t.worse k !worse;
  A.set t.better k !better

let advance t i =
  let m = A.length t.back in
  let tie = coin (m + i) and x = A.get t.live i and rank = ref m in
  for k = 1 to last - 1 do
    rank := back_rank t (unbox (x -. A.get t.grid k)) tie !rank;
    bet t i k !rank
  done

(* Outside these limits every shifted result clears the entire backtest.
   Step out before subtracting too, in case x - gap rounds back to a tie. *)
let extremes t =
  let top = Float.next_after (A.get t.back (A.length t.back - 1)) infinity in
  let bottom = Float.next_after (A.get t.back 0) neg_infinity in
  #{ low = unbox (Float.next_after (box t.smallest -. top) neg_infinity);
     high = unbox (Float.next_after (box t.largest -. bottom) infinity) }

let replay t n (bounds : gap) =
  let a = Float.max (-.max_float) (box bounds.#low) and b = Float.min max_float (box bounds.#high) in
  let previous = ref a in
  for k = 1 to last - 1 do
    let p = float (k - 1) /. float (last - 2) in
    let g = if Float.is_finite (b -. a) then a +. p *. (b -. a) else (1. -. p) *. a +. p *. b in
    previous := Float.max !previous (Float.min b g);
    A.set t.grid k !previous;
    for j = 16 * k to 16 * k + 15 do A.set t.bets j (1. /. 16.) done
  done;
  for i = 0 to n - 1 do advance t i done;
  t.replayed <- n

(* A sum of opposing bets needn't be monotone. On [a,b] the worse
   bets are worth at least their value at a, the better ones at b.
   Only discard a whole interval when even that sum rules it out. *)
let bounds t =
  let outer = extremes t in
  let l = ref 0 and h = ref last in
  while !l < last && A.get t.worse !l +. A.get t.better (!l + 1) >= 20. do incr l done;
  while !h > 0 && A.get t.worse (!h - 1) +. A.get t.better !h >= 20. do decr h done;
  let low =
    if A.get t.worse 0 +. A.get t.better 0 < 20. then neg_infinity
    else if !l = 0 then box outer.#low else A.get t.grid !l in
  let high =
    if A.get t.worse last +. A.get t.better last < 20. then infinity
    else if !h = last then box outer.#high else A.get t.grid !h in
  (* If every cell is excluded, even a constant shift fails to fit.
     Keep the whole observed spread in the absence of an empty answer. *)
  if !l > !h then #(outer, false)
  else
    let narrow = !h - !l <= 16 in
    let edge = (!l = 0 && Float.is_finite low) || (!h = last && Float.is_finite high) in
    #(#{ low = unbox low; high = unbox high }, narrow || edge)

let estimate t i =
  let n = i + 1 in
  bet t i 0 (A.length t.back);
  bet t i last 0;
  if t.replayed = 0 && A.get t.better 0 +. A.get t.worse 0 < 20.
     && A.get t.better last +. A.get t.worse last < 20.
  then #{ low = unbox neg_infinity; high = unbox infinity }
  else begin
    if t.replayed = 0 then replay t n (extremes t) else advance t i;
    let #(range, move) = bounds t in
    (* Even with coarse prices or no spread at all, the sum of replay
       lengths is at most twice the number of results. *)
    if move && t.replayed <= n / 2 then begin
      let outer = extremes t in
      let low = Float.max (box range.#low) (box outer.#low) in
      let high = Float.min (box range.#high) (box outer.#high) in
      let padding = (high -. low) *. 0.5 in
      replay t n #{ low = unbox (low -. padding); high = unbox (high +. padding) };
      let #(range, _) = bounds t in
      range
    end else range
  end

let[@zero_alloc] add t x =
  if not (Float.is_finite x) then invalid_arg "Still.add: non-finite result";
  let i = t.length and m = A.length t.back in
  if i >= limit - m then invalid_arg "Still.add: full";
  grow t i;
  A.set t.live i x;
  insert t i;
  update t i (coin (m + i));
  t.smallest <- unbox (Float.min (box t.smallest) x);
  t.largest <- unbox (Float.max (box t.largest) x);
  let #{ low; high } = estimate t i in
  A.set t.lows i (box low);
  A.set t.highs i (box high);
  t.length <- i + 1

let read t column i =
  if i < 0 || i >= t.length then invalid_arg "Still: no such row";
  unbox (A.get column i)

let result t i = read t t.live i
let chance_at t i = read t t.chances i
let gap_at t i = #{ low = read t t.lows i; high = read t t.highs i }
let gap t =
  if t.length = 0 then #{ low = unbox neg_infinity; high = unbox infinity }
  else gap_at t (t.length - 1)

let wait t ~worse =
  if not (worse > 0. && Float.is_finite worse) then invalid_arg "Still.wait: need a finite positive fall";
  let m = A.length t.back in
  (* Group equal shifted observations. Their insertion positions are
     uniform across the entire tied block, including both ends. Two
     cursors visit each backtest row at most once. *)
  let growth = A.make 8 0. and first = ref 0 and lo = ref 0 and hi = ref 0 in
  while !first < m do
    let x = A.get t.back !first -. worse and stop = ref (!first + 1) in
    while !stop < m && A.get t.back !stop -. worse = x do incr stop done;
    while !lo < m && A.get t.back !lo < x do incr lo done;
    while !hi < m && A.get t.back !hi <= x do incr hi done;
    let weight = float (!stop - !first) /. (float (!hi - !lo) +. 1.) in
    for rank = !lo to !hi do
      let z = 1. -. 2. *. (float rank +. 0.5) /. (float m +. 1.) in
      for j = 0 to 7 do
        A.set growth j (A.get growth j +. weight *. log1p (stake j *. z))
      done
    done;
    first := !stop
  done;
  (* One stake starts with 1/16. As live rows accumulate they dilute
     the comparison with the backtest. Fit a loss of 3.7/m in log
     growth to median crossing times (see README). *)
  let best = A.fold_left Float.max 0. growth -. 3.7 in
  let rows = log (20. *. 16.) *. float m /. best in
  if best <= 0. || rows >= float max_int then max_int else int_of_float (ceil rows)
