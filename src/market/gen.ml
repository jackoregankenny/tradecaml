(* Deterministic synthetic price data: a geometric random walk with
   GARCH(1,1)-style volatility clustering. Uses xorshift32 on Int32 so the
   sequence is identical natively, under js_of_ocaml and in the plain-JS
   comparison benchmarks (bench/compare/data.js mirrors this file). *)

type rng = { mutable s : int32 }

(* Compare as int: int32 equality is a generic compare under js_of_ocaml. *)
let rng seed = { s = (if Int32.to_int seed = 0 then 0x92D68CA2l else seed) }

let next r =
  let s = r.s in
  let s = Int32.logxor s (Int32.shift_left s 13) in
  let s = Int32.logxor s (Int32.shift_right_logical s 17) in
  let s = Int32.logxor s (Int32.shift_left s 5) in
  r.s <- s;
  let f = Int32.to_float s in
  (if f < 0. then f +. 4294967296. else f) /. 4294967296.

let start_time = 1640995200.  (* 2022-01-01T00:00:00Z *)

let walk ?(seed = 42l) ?(start = start_time) ?(step = 60.) ?(p0 = 100.) n =
  let r = rng seed in
  (* Both arrays have exactly n slots, and the loop writes [0,n). *)
  let xs = Float.Array.create n and ys = Float.Array.create n in
  let base = 0.0009 in
  let a = 0.06 and b = 0.92 in
  let w = base *. base *. (1. -. a -. b) in
  let var = ref (base *. base) and p = ref p0 in
  for i = 0 to n - 1 do
    (* Sum of four uniforms, rescaled to unit variance. *)
    let z = (next r +. next r +. next r +. next r -. 2.) *. sqrt 3. in
    let ret = sqrt !var *. z in
    var := w +. (a *. ret *. ret) +. (b *. !var);
    p := !p *. exp ret;
    Float.Array.unsafe_set xs i (start +. (float_of_int i *. step));
    Float.Array.unsafe_set ys i !p
  done;
  (xs, ys)

(* Next value of an ongoing walk, for simulated live ticks. *)
let tick r ~last ~vol = last *. exp (vol *. (next r +. next r -. 1.) *. sqrt 6.)

(* Synthetic OHLCV bars from the same walk, sampled [sub] times per bar.
   Weekends are skipped, like an exchange calendar, so the bar-index axis
   has gaps to close. Volume rises with the bar's range. *)
let bars ?(seed = 7l) ?(start = start_time) ?(step = 60.) ?(p0 = 100.) ?(sub = 4) n =
  let r = rng seed in
  let b = Bars.create () in
  let base = 0.0009 /. sqrt (float_of_int sub) in
  let a = 0.06 and bb = 0.92 in
  let w = base *. base *. (1. -. a -. bb) in
  let var = ref (base *. base) and p = ref p0 and t = ref start in
  for _ = 1 to n do
    (* Saturday 00:00 jumps to Monday 00:00. *)
    let day = Float.floor (!t /. 86400.) in
    if Float.rem (day +. 3.) 7. = 5. then t := (day +. 2.) *. 86400.;
    let o = !p in
    let hi = ref o and lo = ref o in
    for _ = 1 to sub do
      let z = (next r +. next r +. next r +. next r -. 2.) *. sqrt 3. in
      let ret = sqrt !var *. z in
      var := w +. (a *. ret *. ret) +. (bb *. !var);
      p := !p *. exp ret;
      if !p > !hi then hi := !p;
      if !p < !lo then lo := !p
    done;
    let range = (!hi -. !lo) /. o in
    let volume = Float.round (800. *. (0.4 +. next r) *. (1. +. (range *. 900.))) in
    Bars.append b ~time:!t ~open_:o ~high:!hi ~low:!lo ~close:!p ~volume;
    t := !t +. step
  done;
  b

(* A made-up path through both extremes. Each stop takes a random share,
   on average an even one, of the volume left for it and those after it.
   It is split between two prints, favouring the direction of travel. The
   close takes the rest so the sizes sum to the supplied volume. *)
let synthetic_trades ?(from = 0) ?until b =
  let n = Option.value until ~default:(Bars.length b) in
  if from < 0 || from > n || n > Bars.length b then invalid_arg "Gen.synthetic_trades";
  let tape = Md.Trades.create () and rng = rng 373l in
  for i = from to n - 1 do
    let o = Bars.open_ b i and h = Bars.high b i and l = Bars.low b i and c = Bars.close b i in
    let time = Bars.time b i and v = Bars.volume b i in
    if not (Float.is_finite l && Float.is_finite h && l <= o && o <= h && l <= c && c <= h
            && Float.is_finite v && v >= 0.) then invalid_arg "Gen.synthetic_trades: invalid bar";
    let a, z = if c >= o then l, h else h, l in
    let total = ref 0. and left = ref 33. in
    let print price side amount =
      let size = Float.min (v -. !total) (if v >= 200. && Float.round v = v then Float.round amount else amount) in
      Md.Trades.append tape ~time ~price ~size ~side;
      total := !total +. size
    in
    let leg x y steps =
      for j = 1 to steps do
        let f = float_of_int j /. float_of_int steps in
        let p = if j = steps then y else Float.max l (Float.min h ((1. -. f) *. x +. f *. y)) in
        let buy = (if y >= x then 0.67 else 0.33) +. (0.5 *. (next rng -. 0.5)) in
        let amount = (v -. !total) /. !left *. (0.4 +. 1.2 *. next rng) in
        left := !left -. 1.;
        print p Sell (amount *. (1. -. buy));
        print p Buy (amount *. buy)
      done
    in
    print o (if c >= o then Buy else Sell) (v *. 0.035);
    leg o a 8;
    leg a z 16;
    leg z c 8;
    print c (if c >= z then Buy else Sell) v
  done;
  tape

(* Made-up depth. Each price has a slowly changing background and a
   chance of a large order that lasts for dozens of bars. *)
let synthetic_depth book depth i =
  let b = Book.bars book in
  if i < Book.first book || i >= Book.length book then invalid_arg "Gen.synthetic_depth";
  let q = Float.floor (Bars.close b i /. Book.tick book) in
  if not (Float.abs q < float_of_int (max_int lsr 2)) then invalid_arg "Gen.synthetic_depth";
  let mid = int_of_float q in
  Md.Depth.clear depth;
  for r = Book.row0 book to Book.row0 book + Book.rows book - 1 do
    let d = abs (r - mid) in
    if d > 0 && d <= 140 then begin
      let noise period =
        let bucket = (i + Bars.origin b + (r land 63)) / period in
        let x = (r * 374761393 + (bucket * 668265263)) land 0x3fffffff in
        let x = ((x lxor (x lsr 13)) * 1274126177) land 0x3fffffff in
        float_of_int x /. 1073741824.
      in
      let wall = noise (28 + (r land 63)) and u = noise 7 in
      let size = if wall > 0.96 then 500. +. 75000. *. (wall -. 0.96)
        else 1. +. 150. *. u *. u *. exp (-.float_of_int d /. 42.) in
      Md.Depth.set depth ~side:(if r < mid then Bid else Ask) ~price:r ~size:(int_of_float size)
    end
  done;
  Book.record_at book ~i depth

let synthetic_book b =
  let n = Bars.length b and range = Pyramid.range () in
  if n = 0 then invalid_arg "Gen.synthetic_book: empty bars";
  Bars.price_range b (Int.max 0 (n - Book.cap)) n range;
  let span = Float.max (range.hi -. range.lo) (Float.abs range.hi *. 0.01) in
  let tick = Ticks.nice_step (span /. 600.) in
  let mid = (range.hi +. range.lo) /. (2. *. tick) in
  if not (Float.is_finite mid) then invalid_arg "Gen.synthetic_book: invalid range";
  let book = Book.create ~tick ~row0:(int_of_float mid - 512) ~rows:1024 b in
  let d = Md.Depth.create () in
  for i = Book.first book to n - 1 do synthetic_depth book d i done;
  book
