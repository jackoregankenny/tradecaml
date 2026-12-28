(* A price move is shared between [After] and [Holding] by how much of the
   position is young: bought or sold no more than [after] seconds ago. Young
   trades wait in one queue for all stocks, oldest first, because there is one clock.
   They leave it when the clock passes them. A stock's own share only matters
   when its price moves, and the clock is brought up to date first.

   [young.(s)] is the sum of the lots stock [s] has in the queue, and [waiting.(s)]
   how many trades that is. At zero trades the sum is set to zero, so rounding
   from fractions of a lot can't build up. *)

type part = Edge | After | Holding | Fees

let parts = 4
let index = function Edge -> 0 | After -> 1 | Holding -> 2 | Fees -> 3

type clock = { mutable now : float; after : float }

type t = {
  clock : clock;
  worth : Float.Array.t;
  mids : Float.Array.t;  (* NaN before the first price *)
  held : Float.Array.t;
  young : Float.Array.t;
  waiting : int array;
  made : Float.Array.t;  (* [parts] places for each stock, then for all of them *)
  (* A ring of [queued] trades from [head]. Its size is zero or a power of two. *)
  mutable times : Float.Array.t;
  mutable lots : Float.Array.t;
  mutable stock : int array;
  mutable head : int;
  mutable queued : int;
}

let create ~after ~worth =
  let n = Array.length worth in
  if n = 0 then invalid_arg "Ledger.create: no stocks";
  if not (after >= 0. && Float.is_finite after) then invalid_arg "Ledger.create: after out of range";
  if not (Array.for_all (fun w -> w > 0. && w <= 1e100) worth) then invalid_arg "Ledger.create: worth out of range";
  let zeros n = Float.Array.make n 0. in
  { clock = { now = neg_infinity; after }; worth = Float.Array.of_list (Array.to_list worth);
    mids = Float.Array.make n nan; held = zeros n; young = zeros n; waiting = Array.make n 0;
    made = zeros (parts * (n + 1)); times = zeros 0; lots = zeros 0; stock = [||]; head = 0; queued = 0 }

let stocks t = Array.length t.waiting
let check t s = if s < 0 || s >= stocks t then invalid_arg "Ledger: no such stock"
let small x = Float.abs x <= 1e100

let check_time t time =
  if not (time >= t.clock.now && Float.is_finite time) then invalid_arg "Ledger: time out of range"

let[@inline] add a i x = Float.Array.set a i (Float.Array.get a i +. x)

let[@inline] make t s part x =
  add t.made ((parts * s) + index part) x;
  add t.made ((parts * stocks t) + index part) x

let advance t time =
  t.clock.now <- time;
  while t.queued > 0 && Float.Array.get t.times t.head +. t.clock.after < time do
    let s = t.stock.(t.head) in
    t.waiting.(s) <- t.waiting.(s) - 1;
    if t.waiting.(s) = 0 then Float.Array.set t.young s 0. else add t.young s (-.Float.Array.get t.lots t.head);
    t.head <- (t.head + 1) land (Array.length t.stock - 1);
    t.queued <- t.queued - 1
  done

let[@zero_alloc] price t ~time ~stock mid =
  check t stock;
  if not (small mid) then invalid_arg "Ledger.price: price out of range";
  check_time t time;
  advance t time;
  let move = (mid -. Float.Array.get t.mids stock) *. Float.Array.get t.worth stock in
  if not (Float.is_nan move) then begin
    let young = Float.Array.get t.young stock in
    make t stock After (young *. move);
    make t stock Holding ((Float.Array.get t.held stock -. young) *. move)
  end;
  Float.Array.set t.mids stock mid

(* Straighten the ring out into one twice the size. *)
let[@zero_alloc assume] [@inline never] grow t =
  let size = Array.length t.stock in
  let bigger = Int.max 64 (2 * size) in
  let at i = (t.head + i) land (size - 1) in
  let floats a = Float.Array.init bigger (fun i -> if i < size then Float.Array.get a (at i) else 0.) in
  let times = floats t.times and lots = floats t.lots in
  let stock = Array.init bigger (fun i -> if i < size then t.stock.(at i) else 0) in
  t.times <- times;
  t.lots <- lots;
  t.stock <- stock;
  t.head <- 0

let[@zero_alloc] trade t ~time ~stock ~lots ~price ~fee =
  check t stock;
  if not (small lots && lots <> 0. && small price && small fee) then invalid_arg "Ledger.trade: number out of range";
  check_time t time;
  let mid = Float.Array.get t.mids stock in
  if Float.is_nan mid then invalid_arg "Ledger.trade: this stock has no price yet";
  (* Grow first, as it can run out of memory. An oldest trade about to leave makes room. *)
  if t.queued = Array.length t.stock
     && (t.queued = 0 || Float.Array.get t.times t.head +. t.clock.after >= time)
  then grow t;
  advance t time;
  let i = (t.head + t.queued) land (Array.length t.stock - 1) in
  Float.Array.set t.times i time;
  Float.Array.set t.lots i lots;
  t.stock.(i) <- stock;
  t.queued <- t.queued + 1;
  t.waiting.(stock) <- t.waiting.(stock) + 1;
  add t.young stock lots;
  add t.held stock lots;
  make t stock Edge (lots *. (mid -. price) *. Float.Array.get t.worth stock);
  make t stock Fees (-.fee)

let[@zero_alloc] carry t ~stock ~lots =
  check t stock;
  if not (small lots) then invalid_arg "Ledger.carry: lots out of range";
  add t.held stock lots

let[@zero_alloc] position t ~stock =
  check t stock;
  Float_u.of_float (Float.Array.get t.held stock)

let[@zero_alloc] part t part = Float_u.of_float (Float.Array.get t.made ((parts * stocks t) + index part))

let[@zero_alloc] part_of t ~stock part =
  check t stock;
  Float_u.of_float (Float.Array.get t.made ((parts * stock) + index part))

let[@zero_alloc] read t into =
  if Array.length into <> parts then invalid_arg "Ledger.read: need four places";
  for p = 0 to parts - 1 do into.(p) <- Float.Array.get t.made ((parts * stocks t) + p) done
