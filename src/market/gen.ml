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
