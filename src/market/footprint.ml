open Md

(* Bars are counted by physical position, [i + Bars.origin], so older ones
   can load without moving anything. [cells] starts at the first traded bar.
   A cell's buffers hold rows of 2^[shift] ticks from row [base], and cover
   ticks [lo..hi]. The shift grows when a bar would pass [cap] rows. Its two
   largest prints have negative sizes for sells, zero for none. *)
type cell = {
  mutable shift : int;
  mutable base : int;
  mutable lo : int;
  mutable hi : int;
  mutable sells : Float.Array.t;
  mutable buys : Float.Array.t;
  mutable price0 : float#;
  mutable size0 : float#;
  mutable price1 : float#;
  mutable size1 : float#;
}

type t = {
  given : bool;  (* the caller chose the tick *)
  mutable owner : Bars.t or_null;
  mutable tape : Trades.t;
  mutable origin : int;  (* the tape's *)
  mutable seen : int;  (* its trades counted *)
  mutable left : int;  (* the bars counted, by position: [left, right) *)
  mutable right : int;
  mutable bar : int;  (* the last trade's *)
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

let cap = 65_536

(* Rows stay within ±2^29, so differences fit a browser's int. *)
let limit = 536_870_912.

let create ?tick () =
  let given = Option.is_some tick and tick = Option.value tick ~default:1. in
  if not (tick > 0. && Float.is_finite tick) then invalid_arg "Footprint.create";
  { given; owner = Null; tape = Trades.create (); tick = Float_u.of_float tick; origin = 0; seen = 0;
    left = 0; right = 0; bar = 0; up = true; start = 0; cells = [||]; recorded = 0; r0 = 0; rows = 0;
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

(* 0.29 / 0.01 is just under 29. Forgive such rounding and no more. *)
let[@inline] row tick price =
  let q = price /. tick in
  int_of_float (Float.floor (q +. (Float.abs q *. 1e-12)))

let[@inline always] accept t ~price ~size =
  if not (Float.is_finite price && ((not t.given) || Float.abs price < limit *. tick t)) then
    invalid_arg "Footprint: price outside grid";
  if not (Float.is_finite size && size >= 0.) then invalid_arg "Footprint: invalid size"

let[@zero_alloc] check_trade t ~price ~size = accept t ~price ~size

(* Only growth of the directory and the first buffers of a traded bar
   allocate. Grow handles subsequent changes of price range. *)
let[@zero_alloc assume] [@inline never] new_cell t k r =
  if k >= Array.length t.cells then begin
    let a = Array.make (Grow.next ~have:(Array.length t.cells) ~need:(k + 1)) Null in
    Array.blit t.cells 0 a 0 (Array.length t.cells);
    t.cells <- a
  end;
  let c = { shift = 0; base = r; lo = r; hi = r; sells = Grow.floats 1; buys = Grow.floats 1;
            price0 = #0.; size0 = #0.; price1 = #0.; size1 = #0. } in
  t.cells.(k) <- This c;
  t.recorded <- t.recorded + 1;
  c

let[@inline] find t p =
  let k = p - t.start in
  if k < 0 || k >= Array.length t.cells then Null else t.cells.(k)

(* Join rows in pairs, in place: none moves up, and each lands on a slot
   already read. *)
let[@zero_alloc] halve c =
  let base = c.base asr 1 in
  for k = 0 to Float.Array.length c.buys - 1 do
    let j = ((c.base + k) asr 1) - base in
    let buys = Float.Array.get c.buys k and sells = Float.Array.get c.sells k in
    Float.Array.set c.buys k 0.;
    Float.Array.set c.sells k 0.;
    Float.Array.set c.buys j (Float.Array.get c.buys j +. buys);
    Float.Array.set c.sells j (Float.Array.get c.sells j +. sells)
  done;
  c.base <- base;
  c.shift <- c.shift + 1

let[@zero_alloc] extend c r =
  c.lo <- Int.min c.lo r;
  c.hi <- Int.max c.hi r;
  while (c.hi asr c.shift) - (c.lo asr c.shift) >= cap do halve c done;
  let lo = c.lo asr c.shift and hi = c.hi asr c.shift in
  let n = Float.Array.length c.buys in
  if lo < c.base || hi - c.base >= n then begin
    let span = hi - lo + 1 in
    let len = Grow.next ~have:n ~need:span in
    let base = lo - ((len - span) / 2) in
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

let[@inline always] put t p ~price ~size =
  let r = row (tick t) price in
  if t.recorded = 0 then t.start <- p;
  let c = match find t p with This c -> c | Null -> new_cell t (p - t.start) r in
  extend c r;
  let a = if t.up then c.buys else c.sells and k = (r asr c.shift) - c.base in
  Float.Array.set a k (Float.Array.get a k +. size);
  let signed = Float_u.of_float (if t.up then size else -.size) in
  if size > Float.abs (Float_u.to_float c.size0) then begin
    c.price1 <- c.price0;
    c.size1 <- c.size0;
    c.price0 <- Float_u.of_float price;
    c.size0 <- signed
  end
  else if size > Float.abs (Float_u.to_float c.size1) then begin
    c.price1 <- Float_u.of_float price;
    c.size1 <- signed
  end

(* Can the bars added since the last call change where a counted trade went?
   A new boundary may split the open last bar, and an older bar may take
   trades that came before the first. *)
let[@inline] rebinned t b ~left ~right =
  t.seen > 0
  && ((right > t.right && Trades.time t.tape (t.seen - 1) >= Bars.time b (t.right - left))
     || (left < t.left && Trades.time t.tape 0 < Bars.time b (t.left - left)))

let[@zero_alloc] record t b tape =
  let n = Bars.length b and m = Trades.length tape in
  let left = Bars.origin b in
  let right = left + n in
  let fresh = t.owner != This b || (t.right = t.left && n > 0) in
  let replay = fresh || t.tape != tape || t.origin <> Trades.origin tape || rebinned t b ~left ~right in
  let from = if replay then 0 else t.seen in
  (* Times never go backwards, so the ends vouch for the rest. *)
  if from < m && not (Float.is_finite (Trades.time tape from) && Float.is_finite (Trades.time tape (m - 1)))
  then invalid_arg "Footprint: invalid time";
  let top = ref 0. in
  for j = from to m - 1 do
    let price = Trades.price tape j in
    accept t ~price ~size:(Trades.size tape j);
    top := Float.max !top (Float.abs price)
  done;
  (* A price too far out for rows we chose calls for coarser ones. *)
  let tick = if fresh && not t.given then step b else tick t in
  let fits = !top < limit *. tick in
  let tick = if fits then tick else Ticks.nice_step (!top /. (limit /. 2.)) in
  let replay = replay || not fits in
  let from = if replay then 0 else from in
  if replay then begin
    t.cells <- [||];
    t.recorded <- 0;
    t.up <- true;
    t.owner <- This b;
    t.tape <- tape;
    t.origin <- Trades.origin tape;
    t.tick <- Float_u.of_float tick
  end;
  t.seen <- m;
  t.left <- left;
  t.right <- right;
  let i = ref (if from = 0 then n - 1 else t.bar - left) in
  for j = from to m - 1 do
    let time = Trades.time tape j and price = Trades.price tape j and size = Trades.size tape j in
    if !i >= 0 && Bars.time b !i > time then i := Bars.index_at_or_after b time - 1;
    while !i + 1 < n && Bars.time b (!i + 1) <= time do incr i done;
    t.up <- (match Trades.side tape j with
      | Buy -> true | Sell -> false
      | Unknown ->
          let prev = if j = 0 then nan else Trades.price tape (j - 1) in
          if price > prev then true else if price < prev then false else t.up);
    if !i >= 0 && size > 0. then put t (!i + left) ~price ~size
  done;
  t.bar <- !i + left

let cell t b i =
  if i < 0 || i >= Bars.length b then invalid_arg "Footprint: invalid bar";
  if t.owner != This b then Null else find t (i + Bars.origin b)

let span t b i = match cell t b i with Null -> 0 | This c -> c.hi - c.lo + 1

let[@inline] group r m = if r >= 0 then r / m else ((r + 1) / m) - 1

let[@zero_alloc] fill t b i ~merge =
  if merge <= 0 then invalid_arg "Footprint.fill";
  match cell t b i with
  | Null -> t.rows <- 0; t.r0 <- 0
  | This c ->
      let r0 = group c.lo merge in
      let n = group c.hi merge - r0 + 1 in
      if n > Float.Array.length t.bid then begin
        if n > 1 lsl 24 then invalid_arg "Footprint.fill: too many rows";
        t.bid <- Grow.floats (n + (n / 2));
        t.ask <- Grow.floats (n + (n / 2))
      end;
      t.r0 <- r0;
      t.rows <- n;
      for k = 0 to n - 1 do Float.Array.set t.bid k 0.; Float.Array.set t.ask k 0. done;
      for r = c.lo asr c.shift to c.hi asr c.shift do
        let k = group (Int.max c.lo (r lsl c.shift)) merge - r0 and j = r - c.base in
        Float.Array.set t.bid k (Float.Array.get t.bid k +. Float.Array.get c.sells j);
        Float.Array.set t.ask k (Float.Array.get t.ask k +. Float.Array.get c.buys j)
      done

let print t i m =
  if i < 0 || i >= t.right - t.left || m < 0 || m > 1 then invalid_arg "Footprint: invalid print";
  find t (i + t.left)

let[@inline] signed t i m =
  match print t i m with Null -> 0. | This c -> Float_u.to_float (if m = 0 then c.size0 else c.size1)

let trade_size t i m = Float.abs (signed t i m)
let trade_buy t i m = signed t i m > 0.
let trade_price t i m =
  match print t i m with
  | This c when signed t i m <> 0. -> Float_u.to_float (if m = 0 then c.price0 else c.price1)
  | _ -> nan
