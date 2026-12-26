(* Footprint: see the interface. [fill] writes one bar's rows into [bid] and
   [ask], from a recorded cell or synthesised; [sync] records live trades
   into cells kept from physical position [p0]. *)

type cell = { mutable c_r0 : int; mutable c_bid : Float.Array.t; mutable c_ask : Float.Array.t }

type t = {
  mutable owner : Bars.t;
  mutable tick : float;
  (* the last [fill] *)
  mutable r0 : int;
  mutable rows : int;
  mutable bid : Float.Array.t;
  mutable ask : Float.Array.t;
  (* bars recorded from live trades: physical positions [p0, p0 + nrec) *)
  mutable cells : cell array;
  mutable p0 : int;
  mutable nrec : int;
  (* the last bar at the last sync *)
  mutable last_p : int;
  mutable last_high : float;
  mutable last_low : float;
  mutable last_close : float;
  mutable last_vol : float;
  mutable up : bool;  (* side of the last trade *)
}

let no_bars = Bars.create ()

let create () =
  { owner = no_bars; tick = 1.; r0 = 0; rows = 0; bid = Float.Array.make 64 0.; ask = Float.Array.make 64 0.;
    cells = [||]; p0 = 0; nrec = 0; last_p = min_int; last_high = 0.; last_low = 0.; last_close = 0.; last_vol = 0.; up = true }

let tick t = t.tick
let row0 t = t.r0
let rows t = t.rows
let check t k = if k < 0 || k >= t.rows then invalid_arg "Footprint: invalid row"
let bid t k = check t k; Float.Array.get t.bid k
let ask t k = check t k; Float.Array.get t.ask k
let recorded t = t.nrec

let[@inline] row t x =
  let q = Float.floor ((x /. t.tick) +. 1e-7) in
  if not (Float.abs q < float_of_int (max_int / 4)) then invalid_arg "Footprint: price outside grid";
  int_of_float q

let[@inline] hash a b =
  let x = ((a * 374761393) + (b * 668265263)) land 0x3fffffff in
  let x = ((x lxor (x lsr 13)) * 1274126177) land 0x3fffffff in
  float_of_int (x lxor (x lsr 16)) /. 1073741824.

(* Row differences and doubled capacities fit by the bound in row.
   clear reserves [0,rows) on both sides. Every walk stays within
   [rl,rh] by clamping both endpoints. A recorded cell has equal bid
   and ask lengths and [0,nrec) is the populated prefix of cells. *)
let[@zero_alloc] clear t n =
  if n > Float.Array.length t.bid then begin
    t.bid <- Grow.floats (2 * n);
    t.ask <- Grow.floats (2 * n)
  end;
  for k = 0 to n - 1 do
    Float.Array.unsafe_set t.bid k 0.;
    Float.Array.unsafe_set t.ask k 0.
  done;
  t.rows <- n

(* Step [s] of the walk trades at price row [r]: a noisy size, mostly on the
   side it's moving. *)
let[@zero_alloc] visit t seed s r up =
  let u = hash seed s and w = hash (seed + 7919) s in
  let size = 0.25 +. (1.5 *. u *. u) in
  let buy = (if up then 0.64 else 0.36) +. (0.3 *. (w -. 0.5)) in
  let k = r - t.r0 in
  Float.Array.unsafe_set t.ask k (Float.Array.unsafe_get t.ask k +. (size *. buy));
  Float.Array.unsafe_set t.bid k (Float.Array.unsafe_get t.bid k +. (size *. (1. -. buy)))

(* Rows after [a] up to [b], from step [s]; returns the next step. *)
let[@zero_alloc] walk t seed s a b =
  let up = b > a and d = abs (b - a) in
  for j = 1 to d do
    visit t seed (s + j) (if up then a + j else a - j) up
  done;
  s + d + 1

(* Inlined so the floats stay unboxed. *)
let[@inline] synth t ~seed ~o ~h ~l ~c ~volume =
  let rl = row t l in
  let rh = Int.max rl (row t h) in
  let clamp r = Int.min rh (Int.max rl r) in
  let ro = clamp (row t o) and rc = clamp (row t c) in
  clear t (rh - rl + 1);
  t.r0 <- rl;
  let rising = c >= o in
  let e1 = if rising then rl else rh and e2 = if rising then rh else rl in
  visit t seed 0 ro rising;
  let s = walk t seed 1 ro e1 in
  let s = walk t seed s e1 e2 in
  ignore (walk t seed s e2 rc : int);
  let total = ref 0. in
  for k = 0 to t.rows - 1 do
    total := !total +. Float.Array.unsafe_get t.bid k +. Float.Array.unsafe_get t.ask k
  done;
  let scale = if !total > 0. then volume /. !total else 0. in
  for k = 0 to t.rows - 1 do
    Float.Array.unsafe_set t.bid k (Float.round (Float.Array.unsafe_get t.bid k *. scale));
    Float.Array.unsafe_set t.ask k (Float.round (Float.Array.unsafe_get t.ask k *. scale))
  done

(* Fold rows into rows of [m] ticks, in place: row k goes to a row <= k. *)
let[@zero_alloc] merge_rows t m =
  let group r = if r >= 0 then r / m else ((r + 1) / m) - 1 in
  let r0 = group t.r0 in
  let n = group (t.r0 + t.rows - 1) - r0 + 1 in
  for k = 0 to t.rows - 1 do
    let j = group (t.r0 + k) - r0 in
    if j <> k then begin
      Float.Array.unsafe_set t.bid j (Float.Array.unsafe_get t.bid j +. Float.Array.unsafe_get t.bid k);
      Float.Array.unsafe_set t.ask j (Float.Array.unsafe_get t.ask j +. Float.Array.unsafe_get t.ask k);
      Float.Array.unsafe_set t.bid k 0.;
      Float.Array.unsafe_set t.ask k 0.
    end
  done;
  t.r0 <- r0;
  t.rows <- n

let[@inline] seed b i = int_of_float (Float.rem (Bars.time b i) 1073741824.) land 0x3fffffff

let[@zero_alloc] fill t b i ~merge =
  if merge <= 0 || i < 0 || i >= Bars.length b then invalid_arg "Footprint.fill";
  let k = i + Bars.origin b - t.p0 in
  if k >= 0 && k < t.nrec then begin
    let c = Array.unsafe_get t.cells k in
    clear t (Float.Array.length c.c_bid);
    t.r0 <- c.c_r0;
    for j = 0 to t.rows - 1 do
      Float.Array.unsafe_set t.bid j (Float.Array.unsafe_get c.c_bid j);
      Float.Array.unsafe_set t.ask j (Float.Array.unsafe_get c.c_ask j)
    done
  end
  else
    synth t ~seed:(seed b i) ~o:(Bars.open_ b i) ~h:(Bars.high b i) ~l:(Bars.low b i) ~c:(Bars.close b i)
      ~volume:(Bars.volume b i);
  if merge > 1 then merge_rows t merge

(* ---- Recording live trades ---- *)

let reset t b =
  t.owner <- b;
  t.up <- true;
  t.nrec <- 0;
  t.cells <- [||];
  t.last_p <- min_int;
  let n = Bars.length b in
  let k = Int.min n 200 and sum = ref 0. in
  for i = n - k to n - 1 do
    sum := !sum +. Bars.high b i -. Bars.low b i
  done;
  t.tick <- Ticks.nice_step (!sum /. float_of_int (Int.max 1 k) /. 14.)

(* The cell of the last bar [i] (physical position [p]), made on its first
   trade from its footprint before that trade, as the last sync saw it. *)
let cell t b i p =
  let k = p - t.p0 in
  if k >= 0 && k < t.nrec then t.cells.(k)
  else begin
    if k <> t.nrec || t.nrec = 0 then begin
      (* Not next to the recorded bars: start over from here. *)
      t.p0 <- p;
      t.nrec <- 0
    end;
    if p = t.last_p then
      synth t ~seed:(seed b i) ~o:(Bars.open_ b i) ~h:t.last_high ~l:t.last_low ~c:t.last_close
        ~volume:t.last_vol
    else begin
      (* A new bar: empty, at its first price. *)
      clear t 0;
      t.r0 <- row t (Bars.close b i)
    end;
    let c =
      { c_r0 = t.r0; c_bid = Float.Array.sub t.bid 0 t.rows; c_ask = Float.Array.sub t.ask 0 t.rows }
    in
    if t.nrec = Array.length t.cells then
      t.cells <- Array.init (Int.max 16 (2 * t.nrec)) (fun j -> if j < t.nrec then t.cells.(j) else c);
    t.cells.(t.nrec) <- c;
    t.nrec <- t.nrec + 1;
    c
  end

(* [v] traded at price row [r], growing the cell to hold it. *)
let put c r v ~up =
  let n = Float.Array.length c.c_bid in
  if r < c.c_r0 || r >= c.c_r0 + n then begin
    let lo = Int.min r c.c_r0 and hi = Int.max r (c.c_r0 + n - 1) in
    let grow a = Float.Array.init (hi - lo + 1) (fun j ->
      let k = j + lo - c.c_r0 in if k >= 0 && k < n then Float.Array.get a k else 0.) in
    c.c_bid <- grow c.c_bid;
    c.c_ask <- grow c.c_ask;
    c.c_r0 <- lo
  end;
  let a = if up then c.c_ask else c.c_bid and k = r - c.c_r0 in
  Float.Array.set a k (Float.Array.get a k +. v)

let sync t b =
  if b != t.owner then reset t b;
  let n = Bars.length b in
  if n > 0 then begin
    let i = n - 1 in
    let p = i + Bars.origin b and c = Bars.close b i and v = Bars.volume b i in
    let same = p = t.last_p in
    if t.last_p <> min_int && ((same && v > t.last_vol) || p = t.last_p + 1) then begin
      let dv = if same then v -. t.last_vol else v in
      if c > t.last_close then t.up <- true else if c < t.last_close then t.up <- false;
      put (cell t b i p) (row t c) dv ~up:t.up
    end;
    t.last_p <- p;
    t.last_high <- Bars.high b i;
    t.last_low <- Bars.low b i;
    t.last_close <- c;
    t.last_vol <- v
  end
