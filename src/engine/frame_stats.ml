(* Fixed-size ring of samples with percentile summaries. Recording is
   allocation-free; summarising sorts a copy and is meant for occasional
   reporting, not the frame loop. *)

type t = { buf : Float.Array.t; mutable n : int; mutable head : int }

(* A positive capacity and the modulo in add keep head in [0, capacity). *)
let create cap =
  if cap <= 0 then invalid_arg "Frame_stats.create: non-positive capacity";
  { buf = Float.Array.make cap 0.; n = 0; head = 0 }

let add t v =
  Float.Array.unsafe_set t.buf t.head v;
  t.head <- (t.head + 1) mod Float.Array.length t.buf;
  if t.n < Float.Array.length t.buf then t.n <- t.n + 1

let clear t =
  t.n <- 0;
  t.head <- 0

let count t = t.n

type summary = {
  n : int;
  mean : float;
  p50 : float;
  p95 : float;
  p99 : float;
  max : float;
}

let summary (t : t) : summary =
  let n = t.n in
  if n = 0 then { n = 0; mean = nan; p50 = nan; p95 = nan; p99 = nan; max = nan }
  else begin
    let a = Array.init n (fun i -> Float.Array.get t.buf i) in
    Array.sort Float.compare a;
    let pct p = a.(Int.min (n - 1) (Int.max 0 (int_of_float (Float.ceil (p *. float_of_int n)) - 1))) in
    let sum = Array.fold_left ( +. ) 0. a in
    { n; mean = sum /. float_of_int n; p50 = pct 0.5; p95 = pct 0.95; p99 = pct 0.99;
      max = a.(n - 1) }
  end

let count_above (t : t) limit =
  let c = ref 0 in
  for i = 0 to t.n - 1 do
    if Float.Array.get t.buf i > limit then incr c
  done;
  !c
