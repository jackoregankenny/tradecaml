(* Rows [0,length) are written in every history column. Each set bit of
   length stands for a sorted run of that many rows in [order], largest
   run first.

   A place counts each result below twice and each equal one once, so
   equal results share the middle of their places. [places] saves each
   row's place among the live rows at insertion, so replay needs no new
   sort.

   Gap bets run from day one, even after moving the grid. Slots 0 and
   [last] always bet on the two extreme places in the backtest. Between
   them, slots increase in gap and therefore decrease in place. *)

module A = Float.Array
let box = Float_u.to_float
let unbox = Float_u.of_float
(* A place is up to twice the count, and must fit in the browser too. *)
let limit = Int.min 1_073_741_823 (Int.min Sys.max_array_length Sys.max_floatarray_length)
let last = 130
let dense = 48
let[@inline] stake j = 0.9 /. float (1 lsl j)

type change = #{ from : int; worse : bool }
type gap = #{ low : float#; high : float# }

type t = {
  back : A.t;
  expected : float#;
  step : float#;
  mutable length : int;
  mutable live : A.t;
  mutable order : int array;
  mutable scratch : int array;
  mutable places : int array;
  mutable chances : A.t;
  mutable lows : A.t;
  mutable highs : A.t;
  money : A.t;
  runs : A.t;
  powers : int array;
  starts : int array;
  mutable best : int;
  mutable from : int;
  mutable fell : bool;
  mutable reserve : float#;
  mutable smallest : float#;
  mutable largest : float#;
  grid : A.t;
  bets : A.t;
  better : A.t;
  worse : A.t;
  mutable replayed : int;
}

(* Neumaier's sum keeps the small results that huge ones would swallow.
   There are fewer than 2^30, so this scale can't overflow. As a power of
   two it doesn't round either. *)
let average a =
  let sum = ref 0. and lost = ref 0. in
  A.iter (fun x ->
      let x = x *. 0x1p-30 in
      let next = !sum +. x in
      lost := !lost +. (if Float.abs !sum >= Float.abs x then !sum -. next +. x else x -. next +. !sum);
      sum := next) a;
  (!sum +. !lost) /. (float (A.length a) *. 0x1p-30)

let create a =
  let m = A.length a in
  if m = 0 || m > limit then invalid_arg "Still.create: bad backtest length";
  A.iter (fun x -> if not (Float.is_finite x) then invalid_arg "Still.create: non-finite result") a;
  let back = A.copy a in
  A.sort Float.compare back;
  let least = A.get back 0 and most = A.get back (m - 1) in
  let expected = Float.max least (Float.min most (average a)) in
  let step = Float.min max_float (A.get back (m - 1 - m / 4) -. A.get back (m / 4)) in
  let empty = A.create 0 in
  { back; expected = unbox expected; step = unbox step;
    length = 0; live = empty; order = [||]; scratch = [||]; places = [||];
    chances = empty; lows = empty; highs = empty;
    money = A.make 16 (0.5 /. 16.); runs = A.make 16 1.; powers = Array.make 16 0;
    starts = Array.make 16 0;
    best = 0; from = 0; fell = true;
    reserve = #0.5; smallest = unbox infinity; largest = unbox neg_infinity;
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
    t.places <- Grow.ints_keep t.places n ~fill:0;
    t.scratch <- Grow.ints n
  end

let merge t first mid stop =
  let a = ref first and b = ref mid in
  for k = first to stop - 1 do
    if !b = stop || (!a < mid && A.get t.live t.order.(!a) <= A.get t.live t.order.(!b)) then begin
      t.scratch.(k) <- t.order.(!a);
      incr a
    end else begin
      t.scratch.(k) <- t.order.(!b);
      incr b
    end
  done;
  Grow.blit_ints t.scratch first t.order first (stop - first)

(* Past the rows of one run below [x], or below and equal to it. *)
let[@inline always] search_run t x ~equal first stop =
  let lo = ref first and hi = ref stop in
  while !lo < !hi do
    let mid = !lo + ((!hi - !lo) lsr 1) in
    let y = A.get t.live t.order.(mid) in
    if y < x || (equal && y = x) then lo := mid + 1 else hi := mid
  done;
  !lo

let insert t i =
  let x = A.get t.live i and stop = ref i and place = ref 0 in
  while !stop > 0 do
    let first = !stop land (!stop - 1) in
    let below = search_run t x ~equal:false first !stop in
    let upto = search_run t x ~equal:true below !stop in
    place := !place + (below - first) + (upto - first);
    stop := first
  done;
  t.places.(i) <- !place;
  t.order.(i) <- i;
  let size = ref 1 in
  while i land !size <> 0 do
    merge t (i + 1 - 2 * !size) (i + 1 - !size) (i + 1);
    size := 2 * !size
  done

(* How many of the first [stop] backtest rows are below [x], or below and
   equal to it. Search down from [stop] in doubling steps. As gaps
   increase, each answer is close to the one before. *)
let search_back t x ~equal stop =
  let lo = ref 0 and hi = ref stop and step = ref 1 in
  while !hi > 0 && !lo = 0 do
    let j = Int.max 0 (!hi - !step) in
    let y = A.get t.back j in
    if y < box x || (equal && y = box x) then lo := j + 1
    else begin
      hi := j;
      step := if !step > !hi / 2 then !hi else 2 * !step
    end
  done;
  while !lo < !hi do
    let j = !lo + ((!hi - !lo) lsr 1) in
    let y = A.get t.back j in
    if y < box x || (equal && y = box x) then lo := j + 1 else hi := j
  done;
  !lo

(* From almost 1 for the lowest result yet to almost -1 for the highest. *)
let[@inline] score t i place =
  unbox (1. -. float (t.places.(i) + place + 1) /. float (A.length t.back + i + 1))

(* Discard windfalls before the next multiplication or sum can overflow.
   Losing money (including underflow to zero) can only weaken evidence. *)
let[@inline] cap x = if x > 1e300 then 1e300 else x

let[@zero_alloc] chance t = if t.length = 0 then #1. else unbox (A.get t.chances (t.length - 1))
let[@zero_alloc] change t = #{ from = t.from; worse = t.fell }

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

let update t i =
  let x = unbox (A.get t.live i) in
  let upto = search_back t x ~equal:true (A.length t.back) in
  let below = search_back t x ~equal:false upto in
  let z = box (score t i (below + upto)) in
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
  let least = box (chance t) and now = 1. /. !total in
  (* A middle result wins nothing. Any change in the total is rounding. *)
  let fell = z <> 0. && now < least in
  if fell then begin
    t.from <- t.starts.(t.best);
    t.fell <- t.best < 8
  end;
  A.set t.chances i (if fell then now else least)

(* Two results this close may only differ by rounding. *)
let[@inline] slack x gap = 0x1p-50 *. Float.abs x +. 0x1p-50 *. Float.abs gap

(* The worse bets take the highest place that rounding and ties allow, the
   better ones the lowest. *)
let bet t i k ~below ~upto =
  let high = box (score t i (2 * below)) and low = box (score t i (2 * upto)) in
  let worse = ref 0. and better = ref 0. in
  for j = 0 to 7 do
    let p = 16 * k + 2 * j in
    let a = cap (A.get t.bets p *. (1. +. stake j *. low)) in
    let b = cap (A.get t.bets (p + 1) *. (1. -. stake j *. high)) in
    A.set t.bets p a;
    A.set t.bets (p + 1) b;
    worse := !worse +. a;
    better := !better +. b
  done;
  A.set t.worse k !worse;
  A.set t.better k !better

let advance t i =
  let x = A.get t.live i and upto = ref (A.length t.back) in
  for k = 1 to last - 1 do
    let gap = A.get t.grid k in
    let slack = slack x gap in
    upto := search_back t (unbox (x -. gap +. slack)) ~equal:true !upto;
    let below = search_back t (unbox (x -. gap -. slack)) ~equal:false !upto in
    bet t i k ~below ~upto:!upto
  done

let[@inline always] finite x = Float.max (-.max_float) (Float.min max_float x)

(* Outside these limits every shifted result clears the entire backtest.
   Twice the slack at the edge covers the slack of any shift beyond it.
   Huge results can be further apart than the largest number. *)
let extremes t =
  let least = A.get t.back 0 and most = A.get t.back (A.length t.back - 1) in
  let smallest = box t.smallest and largest = box t.largest in
  let low = finite (smallest -. most) and high = finite (largest -. least) in
  #{ low = unbox (low -. 2. *. slack smallest low); high = unbox (high +. 2. *. slack largest high) }

(* Guesses are close together from [low] to [high], then further and
   further apart out to the extremes. So one wild result can't use them
   all up, and an answer that drifts away only gets coarser. *)
let replay t n (range : gap) =
  let outer = extremes t in
  let a = finite (box outer.#low) and b = finite (box outer.#high) in
  let low = Float.max a (box range.#low) and high = Float.min b (box range.#high) in
  let half = Float.max min_float (0.5 *. high -. 0.5 *. low) and center = 0.5 *. low +. 0.5 *. high in
  let far edge = Float.min max_float (Float.abs (edge -. center) /. half) in
  let previous = ref a in
  for k = 1 to last - 1 do
    let p = k - last / 2 in
    let away = Int.abs p in
    let reach =
      if away <= dense then float away /. float dense
      else
        let t = float (away - dense) /. float (last / 2 - 1 - dense) in
        Float.pow (far (if p < 0 then a else b)) (t *. t) in
    let g = if p < 0 then center -. half *. reach else center +. half *. reach in
    previous := if k = last - 1 then b else if k = 1 then a else Float.max !previous (Float.min b g);
    A.set t.grid k !previous;
    for j = 16 * k to 16 * k + 15 do A.set t.bets j (1. /. 16.) done
  done;
  for i = 0 to n - 1 do advance t i done;
  t.replayed <- t.replayed + n

(* A sum of opposing bets needn't rise or fall steadily. But for any gap
   from a to b, the worse bets make at least what they show at a, and the
   better ones what they show at b. Only discard a whole interval when
   even that sum rules it out. *)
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
  (* If every cell is excluded, no constant shift fits. *)
  if !l > !h then #(#{ low = unbox nan; high = unbox nan }, false)
  else
    let narrow = !h - !l <= dense / 2 in
    let edge = (!l < last / 2 - dense && Float.is_finite low) || (!h > last / 2 + dense && Float.is_finite high) in
    #(#{ low = unbox low; high = unbox high }, narrow || edge)

(* Look closer while the budget lasts. In all we replay at most three rows
   for each one added, even with coarse prices or no spread at all. *)
let rec settle t n =
  let #(range, move) = bounds t in
  if move && t.replayed <= 2 * n then begin
    let outer = extremes t in
    let low = Float.max (box range.#low) (box outer.#low) in
    let high = Float.min (box range.#high) (box outer.#high) in
    let padding = 0.5 *. high -. 0.5 *. low in
    replay t n #{ low = unbox (low -. padding); high = unbox (high +. padding) };
    settle t n
  end else range

let estimate t i =
  let n = i + 1 and m = A.length t.back in
  bet t i 0 ~below:m ~upto:m;
  bet t i last ~below:0 ~upto:0;
  if t.replayed > 0 then begin
    advance t i;
    settle t n
  end else if A.get t.better 0 +. A.get t.worse 0 < 20. && A.get t.better last +. A.get t.worse last < 20.
  then #{ low = unbox neg_infinity; high = unbox infinity }
  else begin
    (* Start with shifts up to the middle half of the backtest. *)
    let outer = extremes t in
    let step = if box t.step > 0. then box t.step else box outer.#high *. 0x1p-20 -. box outer.#low *. 0x1p-20 in
    replay t n #{ low = unbox (-.step); high = unbox step };
    settle t n
  end

let[@zero_alloc] add t x =
  if not (Float.is_finite x) then invalid_arg "Still.add: non-finite result";
  let i = t.length and m = A.length t.back in
  if i >= limit - m then invalid_arg "Still.add: full";
  grow t i;
  A.set t.live i x;
  insert t i;
  update t i;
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
  (* As worse results rise, two cursors visit each backtest row once. *)
  let growth = A.make 8 0. and below = ref 0 and upto = ref 0 in
  for i = 0 to m - 1 do
    let x = A.get t.back i -. worse in
    while !below < m && A.get t.back !below < x do incr below done;
    while !upto < m && A.get t.back !upto <= x do incr upto done;
    let z = 1. -. float (!below + !upto + 1) /. float (m + 1) in
    for j = 0 to 7 do A.set growth j (A.get growth j +. log1p (stake j *. z)) done
  done;
  (* One stake starts with 1/16. As live rows accumulate they dilute
     the comparison with the backtest. Fit a loss of 3.7/m in log
     growth to median crossing times (see README). *)
  let best = A.fold_left Float.max 0. growth -. 3.7 in
  let rows = log (20. *. 16.) *. float m /. best in
  if best <= 0. || rows >= float max_int then max_int else int_of_float (ceil rows)
