(* With B = 2^bits, [0,B) has one counter per integer. Each subsequent
   octave [B << s, 2B << s) has B counters of width 2^s. Thus index is
   monotone and the array ending at index(limit) covers every accepted v.
   The total includes overflow and bounds every counter. *)

type t = {
  bits : int;
  limit : int;
  buckets : int array;
  mutable total : int;
  mutable overflow : int;
  mutable least : int;
  mutable greatest : int;
  mutable sum : float#;
}

(* caml_int_clz_tagged_to_untagged is native only. Find the top set
   bit by bisection. Never shift a 32-bit int by 32. *)
let[@inline always] top_bit x =
  let n = if Sys.int_size > 32 && x lsr 32 <> 0 then 32 else 0 in
  let n = if x lsr n >= 65536 then n + 16 else n in
  let n = if x lsr n >= 256 then n + 8 else n in
  let n = if x lsr n >= 16 then n + 4 else n in
  let n = if x lsr n >= 4 then n + 2 else n in
  if x lsr n >= 2 then n + 1 else n

let[@inline] index bits v =
  let shift = top_bit (v lor (1 lsl bits)) - bits in
  (shift lsl bits) + (v lsr shift)

let create ~bits ~limit =
  if bits < 1 || bits > 16 || limit < 0 then invalid_arg "Latency.create: bits or limit";
  { bits; limit; buckets = Array.make (index bits limit + 1) 0;
    total = 0; overflow = 0; least = max_int; greatest = 0; sum = #0. }

let[@zero_alloc] clear t =
  for i = 0 to Array.length t.buckets - 1 do t.buckets.(i) <- 0 done;
  t.total <- 0;
  t.overflow <- 0;
  t.least <- max_int;
  t.greatest <- 0;
  t.sum <- #0.

let[@inline] check_room t n =
  if n > max_int - t.total then invalid_arg "Latency: count exceeds max_int"

let[@inline] add t v =
  t.total <- t.total + 1;
  t.least <- Int.min t.least v;
  t.greatest <- Int.max t.greatest v;
  t.sum <- Float_u.of_float (Float_u.to_float t.sum +. float_of_int v);
  if v > t.limit then t.overflow <- t.overflow + 1
  else begin
    let i = index t.bits v in
    Array.unsafe_set t.buckets i (Array.unsafe_get t.buckets i + 1)
  end

let[@zero_alloc] record t v =
  if v < 0 then invalid_arg "Latency.record: negative value";
  check_room t 1;
  add t v

let[@zero_alloc] record_corrected t ~interval v =
  if v < 0 || interval <= 0 then invalid_arg "Latency.record_corrected: value or interval";
  check_room t (Int.max 1 (v / interval));
  add t v;
  let missing = ref (v - interval) in
  while !missing >= interval do
    add t !missing;
    missing := !missing - interval
  done

let[@zero_alloc] merge ~dst src =
  if dst.bits <> src.bits || dst.limit <> src.limit then invalid_arg "Latency.merge: different shape";
  check_room dst src.total;
  for i = 0 to Array.length dst.buckets - 1 do
    dst.buckets.(i) <- dst.buckets.(i) + src.buckets.(i)
  done;
  dst.total <- dst.total + src.total;
  dst.overflow <- dst.overflow + src.overflow;
  dst.least <- Int.min dst.least src.least;
  dst.greatest <- Int.max dst.greatest src.greatest;
  dst.sum <- Float_u.of_float (Float_u.to_float dst.sum +. Float_u.to_float src.sum)

let[@zero_alloc] count t = t.total
let[@zero_alloc] overflow t = t.overflow
let min t = if t.total = 0 then None else Some t.least
let max t = if t.total = 0 then None else Some t.greatest
let[@zero_alloc] mean t = Float_u.of_float (Float_u.to_float t.sum /. float_of_int t.total)

let bounds t i =
  let shift = Int.max 0 ((i lsr t.bits) - 1) in
  let lo = (i - (shift lsl t.bits)) lsl shift in
  let hi = Int.min t.limit (lo lor ((1 lsl shift) - 1)) in
  #(lo, hi)

let iter t ~f =
  Array.iteri (fun i n ->
    if n > 0 then begin
      let #(lo, hi) = bounds t i in
      f ~lo ~hi ~count:n
    end) t.buckets

type quantile = Empty | Value of int | Overflow

let quantile t q =
  if not (q >= 0. && q <= 1.) then invalid_arg "Latency.quantile: fraction";
  if t.total = 0 then Empty
  else begin
    (* float_of_int max_int can round up beyond the int range. *)
    let n = float_of_int t.total in
    let k = ceil (q *. n) in
    let rank = if k >= n then t.total else Int.max 1 (int_of_float k) in
    if rank > t.total - t.overflow then Overflow
    else begin
      let i = ref 0 and left = ref rank in
      while !left > t.buckets.(!i) do
        left := !left - t.buckets.(!i);
        incr i
      done;
      let #(_, hi) = bounds t !i in
      Value (Int.min hi t.greatest)
    end
  end
