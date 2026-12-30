(* Columnar, append-mostly time series.

   x values must be non-decreasing. Alongside the raw columns we keep a
   min/max pyramid over y (see Pyramid), so range extrema are O(log n) and
   appending or editing a point touches O(log n) summaries. Columns are
   chunked (see Column), so growing never copies. *)

let edit_ring = 64

type t = {
  xs : Column.t;
  ys : Column.t;
  mutable len : int;
  mutable reserved : int;  (* logical end of bulk reservations *)
  pyr : Pyramid.t;  (* min/max over ys *)
  mutable version : int;
  (* Physical position touched by each of the last [edit_ring] mutations
     (max_int: none), slot = version mod edit_ring, so caches can invalidate
     only what changed. *)
  edits : int array;
  index_len : int ref or_null;  (* filled length of xs, shared only by indexed series *)
}

type range = Pyramid.range = { mutable lo : float; mutable hi : float }

let range = Pyramid.range

let create () =
  {
    xs = Column.create ();
    ys = Column.create ();
    len = 0; reserved = 0;
    pyr = Pyramid.create ();
    version = 0;
    edits = Array.make edit_ring 0;
    index_len = Null;
  }

let ensure_iota iota iota_len n =
  if !iota_len < n then begin
    let m = if n > max_int - 4095 then n else (n + 4095) land lnot 4095 in
    Column.reserve iota m;
    for i = !iota_len to m - 1 do
      Column.set iota i (float_of_int i)
    done;
    iota_len := m
  end

(* One read-only column 0, 1, 2, ... shared by every indexed series, filled
   a chunk at a time on demand. *)
let iota = Column.create ()
let iota_len = ref 0

let indexed () =
  { xs = iota; ys = Column.create (); len = 0; reserved = 0; pyr = Pyramid.create (); version = 0;
    edits = Array.make edit_ring 0; index_len = This iota_len }

let length t = t.len
let version t = t.version
let origin t = Column.origin t.ys
let check t i = if i < 0 || i >= t.len then invalid_arg "index out of bounds"
let x t i = check t i; Column.get t.xs i
let y t i = check t i; Column.get t.ys i
let first_x t = x t 0
let last_x t = x t (t.len - 1)
let last_y t = y t (t.len - 1)

let bump t p =
  t.version <- t.version + 1;
  Array.unsafe_set t.edits (t.version land (edit_ring - 1)) p

(* Lowest index mutated after version [v]: [max_int] if nothing changed,
   0 if too much changed to tell (or [v] is from the future). *)
let min_edit_since t v =
  if v = t.version then max_int
  else if v > t.version || (v < 0 && t.version >= 0) || t.version - v > edit_ring then 0
  else begin
    let m = ref max_int in
    for u = v + 1 to t.version do
      let p = Array.unsafe_get t.edits (u land (edit_ring - 1)) in
      if p < !m then m := p
    done;
    if !m = max_int then max_int else !m - origin t
  end

(* Summaries and edit record for logical indices [a, b), just written. *)
let touched t a b =
  if a < 0 || b < a || b > t.len then invalid_arg "Series.touched";
  let o = origin t in
  Pyramid.touch t.pyr t.ys ~lo:o ~hi:(o + t.len) (o + a) (o + b);
  bump t (o + a)

let[@zero_alloc] append t x y =
  let n = t.len in
  if n = max_int then invalid_arg "Series.append: length";
  (match t.index_len with
  | This len ->
    if x <> float_of_int n then invalid_arg "Series.append: an indexed series takes x = length";
    ensure_iota t.xs len (n + 1)
  | Null ->
    if Float.is_nan x || (n > 0 && x < Column.get t.xs (n - 1)) then invalid_arg "Series.append: x must be non-decreasing";
    Column.reserve t.xs (n + 1);
    Column.set t.xs n x);
  Column.reserve t.ys (n + 1);
  Column.set t.ys n y;
  t.len <- n + 1;
  touched t n (n + 1)

let set_y t i y =
  if i < 0 || i >= t.len then invalid_arg "Series.set_y";
  Column.set t.ys i y;
  touched t i (i + 1)

let[@zero_alloc] set_last t y = set_y t (t.len - 1) y

(* Bulk writes for indexed series: [reserve], write [unsafe_ys] directly,
   then [commit] once. *)
let reserve t n =
  let len = match t.index_len with This len -> len | Null -> invalid_arg "Series.reserve: indexed series only" in
  ensure_iota t.xs len n;
  Column.reserve t.ys n;
  t.reserved <- Int.max t.reserved n

let commit t ~from ~len =
  if t.index_len == Null || from < 0 || from > t.len || len < t.len || len > Int.max t.reserved t.len then
    invalid_arg "Series.commit";
  t.len <- len;
  if from < len then touched t from len

let front t k =
  let len = match t.index_len with This len -> len | Null -> invalid_arg "Series.front: indexed series only" in
  if k < 0 || k > max_int - t.len then invalid_arg "Series.front: length";
  let reserved = Int.min t.reserved (max_int - k) + k in
  ensure_iota t.xs len (Int.max reserved (t.len + k));
  Column.prepend t.ys k;
  t.reserved <- reserved;
  t.len <- t.len + k;
  bump t max_int

let of_arrays xs ys =
  let n = Float.Array.length xs in
  if Float.Array.length ys <> n then invalid_arg "Series.of_arrays";
  for i = 0 to n - 1 do
    let x = Float.Array.unsafe_get xs i in
    if Float.is_nan x || (i > 0 && Float.(x < Float.Array.unsafe_get xs (i - 1))) then
      invalid_arg "Series.append: x must be non-decreasing"
  done;
  let t = create () in
  if n > 0 then begin
    Column.reserve t.xs n;
    Column.reserve t.ys n;
    (* A new column's origin is 0, so index i is position i, and [base, stop)
       lies in one chunk of each. *)
    let from = ref 0 in
    while !from < n do
      let base = !from in
      let stop = Int.min n (base + Column.chunk_size t.xs) in
      let cx = Column.chunk t.xs base and cy = Column.chunk t.ys base in
      for i = base to stop - 1 do
        Float.Array.unsafe_set cx (i - base) (Float.Array.unsafe_get xs i);
        Float.Array.unsafe_set cy (i - base) (Float.Array.unsafe_get ys i)
      done;
      from := stop
    done;
    t.len <- n;
    touched t 0 n
  end;
  t

(* Extrema of y over raw indices [i, j). Leaves [r] = (inf, -inf) when the
   range holds no finite values. *)
let[@zero_alloc] minmax t i j r =
  let o = origin t in
  let a = Int.max 0 i and b = Int.min t.len j in
  if a >= b then begin
    r.lo <- infinity;
    r.hi <- neg_infinity
  end
  else Pyramid.minmax t.pyr t.ys (o + a) (o + b) r

(* Extrema over [i, i + 2^bits), clipped to the series. A range that matches
   a pyramid entry is one read; a series created after history arrived may
   not be aligned with the bars' groups, and then this is a plain [minmax]. *)
let[@zero_alloc] minmax_group t i bits r =
  if bits < 0 || bits >= Sys.int_size - 1 then invalid_arg "Series.minmax_group: bits";
  let size = 1 lsl bits in
  if i >= t.len || i <= -size then begin
    r.lo <- infinity;
    r.hi <- neg_infinity
  end
  else if i > t.len - size then minmax t i t.len r
  else if bits >= 4 && i >= 0 && (origin t + i) land (size - 1) = 0 then
    Pyramid.minmax_entry t.pyr (origin t + i) bits r
  else minmax t i (i + size) r

(* First index in [lo, hi) whose x is >= v, or hi. *)
let[@zero_alloc] lower_bound t v lo hi =
  if lo < 0 || hi > t.len || lo > hi then invalid_arg "Series: search range";
  let v = Float_u.to_float v in
  let lo = ref lo and hi = ref hi in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Column.get t.xs mid < v then lo := mid + 1 else hi := mid
  done;
  !lo

(* First index in [lo, hi) whose x is > v, or hi. *)
let[@zero_alloc] upper_bound t v lo hi =
  if lo < 0 || hi > t.len || lo > hi then invalid_arg "Series: search range";
  let v = Float_u.to_float v in
  let lo = ref lo and hi = ref hi in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Column.get t.xs mid <= v then lo := mid + 1 else hi := mid
  done;
  !lo

let nearest t v =
  if t.len = 0 then -1
  else
    let i = lower_bound t (Float_u.of_float v) 0 t.len in
    if i = 0 then 0
    else if i = t.len then t.len - 1
    else if v -. Column.get t.xs (i - 1) <= Column.get t.xs i -. v then i - 1
    else i

(* Bytes held, for memory reporting. *)
let footprint t =
  (if t.index_len == Null then Column.footprint t.xs else 0)
  + Column.footprint t.ys + Pyramid.footprint t.pyr

let unsafe_xs t = t.xs
let unsafe_ys t = t.ys
