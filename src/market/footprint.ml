open Md

(* Cells are indexed from the first traded bar. Each holds two buffers
   covering the same rows and the signed, one-based indices of its two
   largest prints (positive for a buy). Zero means no print. *)
type cell = {
  mutable base : int;
  mutable lo : int;
  mutable hi : int;
  mutable sells : Float.Array.t;
  mutable buys : Float.Array.t;
  mutable first : int;
  mutable second : int;
}

type t = {
  given : bool;  (* the caller chose the tick *)
  mutable owner : Bars.t or_null;
  mutable tape : Trades.t;
  mutable org : int;
  mutable origin : int;
  mutable seen : int;
  mutable bar : int;
  mutable bars : int;
  mutable up : bool;
  mutable start : int;
  mutable cells : cell or_null array;
  mutable recorded : int;
  mutable r0 : int;
  mutable rows : int;
  mutable bid : Float.Array.t;
  mutable ask : Float.Array.t;
  mutable tick : float#;
}

let create ?tick () =
  let given = Option.is_some tick and tick = Option.value tick ~default:1. in
  if not (tick > 0. && Float.is_finite tick) then invalid_arg "Footprint.create";
  { given; owner = Null; tape = Trades.create (); tick = Float_u.of_float tick; org = 0; origin = 0; seen = 0; bar = -1; bars = 0;
    up = true; start = 0; cells = [||]; recorded = 0; r0 = 0; rows = 0;
    bid = Grow.floats 0; ask = Grow.floats 0 }

let[@inline] tick t = Float_u.to_float t.tick
let row0 t = t.r0
let rows t = t.rows
let check t k = if k < 0 || k >= t.rows then invalid_arg "Footprint: invalid row"
let bid t k = check t k; Float.Array.get t.bid k
let ask t k = check t k; Float.Array.get t.ask k
let recorded t = t.recorded

(* Quiet or new markets have little or no range to go by, so rows are
   never finer than a hundred thousandth of the price. *)
let[@inline] step b =
  let n = Bars.length b in
  let k = Int.min n 200 and sum = ref 0. in
  for i = n - k to n - 1 do
    sum := !sum +. (Bars.high b i -. Bars.low b i)
  done;
  let raw = !sum /. float_of_int (Int.max 1 k) /. 14. in
  let raw = if n = 0 then raw else Float.max raw (Float.abs (Bars.close b (n - 1)) *. 1e-5) in
  if Float.is_finite raw then Ticks.nice_step raw else 1.

let[@inline] row tick x =
  let q = Float.floor (x /. tick +. 1e-7) in
  if not (Float.abs q < float_of_int (max_int / 4)) then invalid_arg "Footprint: price outside grid";
  int_of_float q

let[@inline] validate tick price size =
  ignore (row tick price);
  if not (Float.is_finite size && size >= 0.) then invalid_arg "Footprint: invalid size"

let[@zero_alloc] check_trade t b ~price ~size =
  validate (if t.given || (t.owner == This b && t.bars > 0) then tick t else step b) price size

(* Only growth of the directory and the first buffers of a traded bar
   allocate. Grow handles subsequent changes of price range. *)
let[@zero_alloc assume] [@inline never] new_cell t k r =
  if k >= Array.length t.cells then begin
    let a = Array.make (Grow.next ~have:(Array.length t.cells) ~need:(k + 1)) Null in
    Array.blit t.cells 0 a 0 (Array.length t.cells);
    t.cells <- a
  end;
  let c = { base = r; lo = r; hi = r; sells = Grow.floats 1; buys = Grow.floats 1; first = 0; second = 0 } in
  t.cells.(k) <- This c;
  t.recorded <- t.recorded + 1;
  c

let[@inline] find t i =
  let k = i - t.start in
  if k < 0 || k >= Array.length t.cells then Null else t.cells.(k)

let[@zero_alloc] extend c r =
  c.lo <- Int.min c.lo r;
  c.hi <- Int.max c.hi r;
  let n = Float.Array.length c.buys in
  if r < c.base || r - c.base >= n then begin
    let span = c.hi - c.lo + 1 in
    let len = Grow.next ~have:n ~need:span in
    let base = c.lo - ((len - span) / 2) in
    let grow a =
      let b = Grow.floats len in
      for i = 0 to n - 1 do
        let j = c.base + i - base in
        if j >= 0 && j < len then Float.Array.set b j (Float.Array.get a i)
      done;
      b
    in
    c.buys <- grow c.buys;
    c.sells <- grow c.sells;
    c.base <- base
  end

let[@inline] size tape p = if p = 0 then 0. else Trades.size tape (abs p - 1)

let[@zero_alloc] put t i j =
  let p = Trades.price t.tape j and v = Trades.size t.tape j in
  let r = row (tick t) p in
  if t.recorded = 0 then t.start <- i;
  let c = match find t i with This c -> c | Null -> new_cell t (i - t.start) r in
  extend c r;
  let a = if t.up then c.buys else c.sells and k = r - c.base in
  Float.Array.set a k (Float.Array.get a k +. v);
  let print = if t.up then j + 1 else -(j + 1) in
  if v > size t.tape c.first then (c.second <- c.first; c.first <- print)
  else if v > size t.tape c.second then c.second <- print

let[@zero_alloc] record t b tape =
  let n = Bars.length b and m = Trades.length tape in
  let fresh = t.owner != This b || (t.bars = 0 && n > 0) in
  (* An appended boundary can split the old open-ended bar. A prepend
     can change even the first unknown side, so replay in time order. *)
  let replay = fresh || t.tape != tape || t.org <> Bars.origin b || t.origin <> Trades.origin tape
    || (n > t.bars && t.seen > 0 && Trades.time tape (t.seen - 1) >= Bars.time b t.bars) in
  let tick = if fresh && not t.given then step b else tick t and from = if replay then 0 else t.seen in
  for j = from to m - 1 do
    validate tick (Trades.price tape j) (Trades.size tape j)
  done;
  if replay then begin
    t.cells <- [||];
    t.recorded <- 0;
    t.up <- true;
    t.owner <- This b;
    t.tape <- tape;
    t.org <- Bars.origin b;
    t.origin <- Trades.origin tape;
    t.tick <- Float_u.of_float tick
  end;
  t.seen <- m;
  t.bars <- n;
  let i = ref (if from = 0 then n - 1 else t.bar) in
  for j = from to m - 1 do
    let time = Trades.time tape j in
    if !i >= 0 && Bars.time b !i > time then i := Bars.index_at_or_after b time - 1;
    while !i + 1 < n && Bars.time b (!i + 1) <= time do incr i done;
    t.up <- (match Trades.side tape j with
      | Buy -> true | Sell -> false
      | Unknown ->
          let p = Trades.price tape j and prev = if j = 0 then nan else Trades.price tape (j - 1) in
          if p > prev then true else if p < prev then false else t.up);
    if !i >= 0 && Trades.size tape j > 0. then put t !i j
  done;
  t.bar <- !i

let cell t b i =
  if i < 0 || i >= Bars.length b then invalid_arg "Footprint: invalid bar";
  if t.owner != This b then Null else find t (i + Bars.origin b - t.org)

let has_trades t b i = match cell t b i with Null -> false | This _ -> true

let[@inline] group r m = if r >= 0 then r / m else ((r + 1) / m) - 1

let[@zero_alloc] fill t b i ~merge =
  if merge <= 0 then invalid_arg "Footprint.fill";
  match cell t b i with
  | Null -> t.rows <- 0; t.r0 <- 0
  | This c ->
      t.r0 <- group c.lo merge;
      let n = group c.hi merge - t.r0 + 1 in
      if n > Float.Array.length t.bid then begin
        t.bid <- Grow.floats (2 * n);
        t.ask <- Grow.floats (2 * n)
      end;
      t.rows <- n;
      for k = 0 to n - 1 do Float.Array.set t.bid k 0.; Float.Array.set t.ask k 0. done;
      for r = c.lo to c.hi do
        let k = group r merge - t.r0 and j = r - c.base in
        Float.Array.set t.bid k (Float.Array.get t.bid k +. Float.Array.get c.sells j);
        Float.Array.set t.ask k (Float.Array.get t.ask k +. Float.Array.get c.buys j)
      done

let print t i m =
  if i < 0 || i >= t.bars || m < 0 || m > 1 then invalid_arg "Footprint: invalid print";
  match find t i with Null -> 0 | This c -> if m = 0 then c.first else c.second

let trade_size t i m = size t.tape (print t i m)
let trade_buy t i m = print t i m > 0
let trade_price t i m =
  let p = print t i m in
  if p = 0 then nan else Trades.price t.tape (abs p - 1)
