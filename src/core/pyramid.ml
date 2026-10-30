(* Min/max pyramid over a growable float column.

   Level 0 summarises complete blocks of [block] raw values, and each level
   above summarises pairs of complete entries of the level below. Range
   extrema are then O(block + log n), and appending or editing a value
   touches O(log n) summaries. The column itself belongs to the caller and is
   passed in on every call, since growing it replaces the array. *)

let block_bits = 4
let block = 1 lsl block_bits

type level = {
  mutable mins : Float.Array.t;
  mutable maxs : Float.Array.t;
  mutable n : int;
}

type t = { mutable levels : level array; mutable nlevels : int }

(* A float-only record is stored flat, so updating it never allocates. *)
type range = { mutable lo : float; mutable hi : float }

let range () = { lo = infinity; hi = neg_infinity }

let grow a used need =
  let cap = Float.Array.length a in
  if need <= cap then a
  else begin
    let b = Float.Array.create (Int.max need (Int.max 64 (2 * cap))) in
    Float.Array.blit a 0 b 0 used;
    b
  end

let new_level () = { mins = Float.Array.create 0; maxs = Float.Array.create 0; n = 0 }
let create () = { levels = Array.init 4 (fun _ -> new_level ()); nlevels = 0 }

let level t l =
  if l >= t.nlevels then begin
    if l >= Array.length t.levels then begin
      let a = Array.init (2 * Array.length t.levels) (fun _ -> new_level ()) in
      Array.blit t.levels 0 a 0 t.nlevels;
      t.levels <- a
    end;
    t.nlevels <- l + 1
  end;
  t.levels.(l)

(* NaN never wins a comparison, so missing values are skipped. *)
let scan_into ys i j r =
  for k = i to j - 1 do
    let v = Float.Array.unsafe_get ys k in
    if v < r.lo then r.lo <- v;
    if v > r.hi then r.hi <- v
  done

let take lv k r =
  let lo = Float.Array.unsafe_get lv.mins k and hi = Float.Array.unsafe_get lv.maxs k in
  if lo < r.lo then r.lo <- lo;
  if hi > r.hi then r.hi <- hi

let scratch = range ()

let raw_block ys b =
  scratch.lo <- infinity;
  scratch.hi <- neg_infinity;
  let s = b lsl block_bits in
  scan_into ys s (s + block) scratch

let combine lv k dst p =
  let a = Float.Array.unsafe_get lv.mins (2 * k)
  and b = Float.Array.unsafe_get lv.mins ((2 * k) + 1) in
  Float.Array.unsafe_set dst.mins p (if b < a then b else a);
  let a = Float.Array.unsafe_get lv.maxs (2 * k)
  and b = Float.Array.unsafe_get lv.maxs ((2 * k) + 1) in
  Float.Array.unsafe_set dst.maxs p (if b > a then b else a)

let push lv lo hi =
  lv.mins <- grow lv.mins lv.n (lv.n + 1);
  lv.maxs <- grow lv.maxs lv.n (lv.n + 1);
  Float.Array.unsafe_set lv.mins lv.n lo;
  Float.Array.unsafe_set lv.maxs lv.n hi;
  lv.n <- lv.n + 1

let rec cascade t l =
  let lv = t.levels.(l) in
  if lv.n land 1 = 0 then begin
    let up = level t (l + 1) in
    push up 0. 0.;
    combine lv ((lv.n / 2) - 1) up (up.n - 1);
    cascade t (l + 1)
  end

let appended t ys len =
  if len land (block - 1) = 0 then begin
    raw_block ys ((len lsr block_bits) - 1);
    push (level t 0) scratch.lo scratch.hi;
    cascade t 0
  end

let changed t ys i =
  let b = i lsr block_bits in
  if t.nlevels > 0 && b < t.levels.(0).n then begin
    raw_block ys b;
    let l0 = t.levels.(0) in
    Float.Array.unsafe_set l0.mins b scratch.lo;
    Float.Array.unsafe_set l0.maxs b scratch.hi;
    let l = ref 0 and k = ref (b / 2) in
    while !l + 1 < t.nlevels && !k < t.levels.(!l + 1).n do
      combine t.levels.(!l) !k t.levels.(!l + 1) !k;
      incr l;
      k := !k / 2
    done
  end

let minmax t ys len i j r =
  let i = Int.max 0 i and j = Int.min len j in
  r.lo <- infinity;
  r.hi <- neg_infinity;
  if j - i <= 2 * block then scan_into ys i j r
  else begin
    let bi = (i + block - 1) lsr block_bits and bj = j lsr block_bits in
    scan_into ys i (bi lsl block_bits) r;
    scan_into ys (bj lsl block_bits) j r;
    let bi = ref bi and bj = ref bj and l = ref 0 in
    while !bi < !bj do
      let lv = t.levels.(!l) in
      if !bi land 1 = 1 then begin
        take lv !bi r;
        incr bi
      end;
      if !bj land 1 = 1 then begin
        decr bj;
        take lv !bj r
      end;
      bi := !bi lsr 1;
      bj := !bj lsr 1;
      incr l
    done
  end

let footprint t =
  let f = ref 0 in
  for l = 0 to t.nlevels - 1 do
    f := !f + (16 * Float.Array.length t.levels.(l).mins)
  done;
  !f

(* Recompute every summary covering index [i] or later, for a column now
   [len] long: truncate each level to the entries before [i]'s, then
   rebuild upward in tight loops. O(len - i), and far cheaper per value
   than [appended] when many values changed at once. *)
let rebuild_from t ys len i =
  let complete = len lsr block_bits in
  if complete > 0 || t.nlevels > 0 then begin
    let l0 = level t 0 in
    let from = ref (i lsr block_bits) in
    if l0.n > !from then l0.n <- !from;
    for b = l0.n to complete - 1 do
      raw_block ys b;
      push l0 scratch.lo scratch.hi
    done;
    let l = ref 0 in
    while t.levels.(!l).n >= 2 do
      let below = t.levels.(!l) in
      let up = level t (!l + 1) in
      from := !from / 2;
      if up.n > !from then up.n <- !from;
      for k = up.n to (below.n / 2) - 1 do
        push up 0. 0.;
        combine below k up k
      done;
      incr l
    done
  end
