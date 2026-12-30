(* Min/max pyramid over a chunked float column.

   Level 0 summarises complete blocks of [block] raw values, and each level
   above summarises pairs of complete entries of the level below. Range
   extrema are then O(block + log n), and appending or editing a value
   touches O(log n) summaries.

   Everything is pinned to the column's physical positions, which never move
   (see Column), so entry e of level l always covers the same values and can
   be filled in from either end. An entry exists once all of its values do:
   which ones those are follows from the column's extent [lo, hi), so levels
   keep no lengths of their own. *)

let block_bits = 4
let block = 1 lsl block_bits

type level = { mins : Column.t; maxs : Column.t }

(* A float-only record is stored flat, so updating it never allocates. *)
type range = { mutable lo : float; mutable hi : float }

let range () = { lo = infinity; hi = neg_infinity }

type t = { mutable levels : level array; mutable nlevels : int; scratch : range }

(* Higher levels hold ever fewer entries, so they get smaller chunks. *)
let new_level l =
  let bits = Int.max 6 (10 - l) in
  { mins = Column.create ~bits (); maxs = Column.create ~bits () }

let create () = { levels = [||]; nlevels = 0; scratch = range () }

(* A new top level: growth, so assumed allocation-free (see Grow). *)
let[@zero_alloc assume] [@inline never] add_level t l =
  if l >= Array.length t.levels then begin
    let a = Array.make (Int.max 8 (2 * Array.length t.levels)) (new_level l) in
    Array.blit t.levels 0 a 0 t.nlevels;
    t.levels <- a
  end;
  t.levels.(l) <- new_level l;
  t.nlevels <- l + 1

let level t l =
  if l >= t.nlevels then add_level t l;
  t.levels.(l)

(* NaN never wins a comparison, so missing values are skipped. *)
let scan_into ys i j r =
  let p = ref i in
  while !p < j do
    let chunk = Column.chunk ys !p and off = Column.offset ys !p in
    let n = Int.min (j - !p) (Column.chunk_size ys - off) in
    for q = off to off + n - 1 do
      let v = Float.Array.unsafe_get chunk q in
      if v < r.lo then r.lo <- v;
      if v > r.hi then r.hi <- v
    done;
    p := !p + n
  done

let take lv e r =
  let lo = Column.raw lv.mins e and hi = Column.raw lv.maxs e in
  if lo < r.lo then r.lo <- lo;
  if hi > r.hi then r.hi <- hi

(* A block starts at a multiple of its size, so it lies within one chunk
   whenever chunks are at least as long. *)
let raw_block t ys b =
  let s = b lsl block_bits and l0 = t.levels.(0) in
  if Column.chunk_size ys >= block then begin
    let chunk = Column.chunk ys s and off = Column.offset ys s in
    let lo = ref infinity and hi = ref neg_infinity in
    for q = off to off + block - 1 do
      let v = Float.Array.unsafe_get chunk q in
      if v < !lo then lo := v;
      if v > !hi then hi := v
    done;
    Column.raw_set l0.mins b !lo;
    Column.raw_set l0.maxs b !hi
  end
  else begin
    let scratch = t.scratch in
    scratch.lo <- infinity;
    scratch.hi <- neg_infinity;
    scan_into ys s (s + block) scratch;
    Column.raw_set l0.mins b scratch.lo;
    Column.raw_set l0.maxs b scratch.hi
  end

let combine below e up =
  let a = Column.raw below.mins (2 * e) and b = Column.raw below.mins ((2 * e) + 1) in
  Column.raw_set up.mins e (if b < a then b else a);
  let a = Column.raw below.maxs (2 * e) and b = Column.raw below.maxs ((2 * e) + 1) in
  Column.raw_set up.maxs e (if b > a then b else a)

let reserve lv a b =
  Column.reserve_raw lv.mins a b;
  Column.reserve_raw lv.maxs a b

(* Physical positions [a, b) of a column extending over [lo, hi) were
   written: recompute every complete entry covering them, and stop as soon
   as a level has none, as for a value in a block that isn't full yet. *)
let[@zero_alloc] [@inline never] touch_blocks t ys ~lo ~hi a b =
  if a < b then begin
    let first = ref ((lo + block - 1) asr block_bits) and stop = ref (hi asr block_bits) in
    let ea = ref (Int.max (a asr block_bits) !first)
    and eb = ref (Int.min (((b - 1) asr block_bits) + 1) !stop) in
    if !ea < !eb then begin
      reserve (level t 0) !ea !eb;
      for e = !ea to !eb - 1 do
        raw_block t ys e
      done;
      let l = ref 0 and go = ref true in
      while !go do
        first := (!first + 1) asr 1;
        stop := !stop asr 1;
        let pa = Int.max (!ea asr 1) !first and pb = Int.min (((!eb - 1) asr 1) + 1) !stop in
        if pa < pb then begin
          let up = level t (!l + 1) and below = t.levels.(!l) in
          reserve up pa pb;
          for e = pa to pb - 1 do
            combine below e up
          done;
          ea := pa;
          eb := pb;
          incr l
        end
        else go := false
      done
    end
  end

(* The last value changed and its block isn't full, so it has no entry yet:
   15 appends in 16, worth deciding without a call. *)
let[@inline] touch t ys ~lo ~hi a b =
  if not (b = hi && a = b - 1 && hi land (block - 1) <> 0) then touch_blocks t ys ~lo ~hi a b

(* Extrema over physical positions [i, j), which must lie in the column. *)
let[@zero_alloc] minmax t ys i j r =
  r.lo <- infinity;
  r.hi <- neg_infinity;
  if j - i <= 2 * block then scan_into ys i j r
  else begin
    let bi = (i + block - 1) asr block_bits and bj = j asr block_bits in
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
      bi := !bi asr 1;
      bj := !bj asr 1;
      incr l
    done
  end

(* Extrema of the one entry covering [p, p + 2^bits): p must be a multiple
   of 2^bits, bits >= block_bits, and the range must lie in the column. *)
let[@zero_alloc] minmax_entry t p bits r =
  r.lo <- infinity;
  r.hi <- neg_infinity;
  take t.levels.(bits - block_bits) (p asr bits) r

let footprint t =
  let f = ref 0 in
  for l = 0 to t.nlevels - 1 do
    f := !f + Column.footprint t.levels.(l).mins + Column.footprint t.levels.(l).maxs
  done;
  !f
