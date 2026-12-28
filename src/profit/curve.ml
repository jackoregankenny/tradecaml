(* Rows [0,length) are reserved and written in every column. Level b holds
   one entry per complete, aligned run of 2^b rows, starting at b = 5.
   Entries never change. Each gives the extremes, the LAST row at the high
   and the largest drop within the run.

   A spell closes only on reaching the running high again. At each fork we
   also keep the best spell closing in the right half given the left half's
   last high. If an incoming high is reached in the left half, the right
   half therefore costs one lookup. Otherwise we can skip the left half.
   Only the query's very end can leave a winning spell open. *)

let block_bits = 5
let block = 1 lsl block_bits

type level = {
  mutable lows : Float.Array.t;
  mutable highs : Float.Array.t;
  mutable drops : Float.Array.t;
  mutable peaks : int array;
  mutable starts : int array;
  mutable ends : int array;
}

type t = {
  parts : Column.t array;
  times : Column.t;
  totals : Column.t;
  levels : level array;
  mutable length : int;
}

type range = #{ low : float#; high : float# }
type fall = #{ drop : float#; peak : int; trough : int; back : int }
type spell = #{ from : int; until : int; over : bool }

let create ~parts =
  if parts < 1 || parts > 255 then invalid_arg "Curve.create: need 1 to 255 parts";
  let empty = Float.Array.create 0 in
  let levels = Array.init Sys.int_size (fun _ ->
      { lows = empty; highs = empty; drops = empty; peaks = [||]; starts = [||]; ends = [||] }) in
  { parts = Array.init parts (fun _ -> Column.create ()); times = Column.create (); totals = Column.create ();
    levels; length = 0 }

let parts t = Array.length t.parts
let length t = t.length

let reserve level bits i =
  let have = Array.length level.peaks in
  if i = have then begin
    let n = Grow.next ~have ~need:(i + 1) in
    level.lows <- Grow.floats_keep level.lows have n;
    level.highs <- Grow.floats_keep level.highs have n;
    level.drops <- Grow.floats_keep level.drops have n;
    if bits > block_bits then begin
      level.starts <- Grow.ints_keep level.starts n ~fill:0;
      level.ends <- Grow.ints_keep level.ends n ~fill:0
    end;
    level.peaks <- Grow.ints_keep level.peaks n ~fill:0
  end

let[@inline] value t i = Column.get t.totals i
let[@inline] duration t a b = Column.get t.times b -. Column.get t.times a

(* An empty winner has start = -1. Even a zero-second spell beats it. *)
type walk = #{ high_row : int; start : int; finish : int }

let begin_at high_row = #{ high_row; start = -1; finish = -1 }

let prefer t (w : walk) start finish =
  if start >= 0 && (w.#start < 0 || duration t start finish > duration t w.#start w.#finish)
  then #{ w with start; finish }
  else w

let visit t (w : walk) row =
  if value t row < value t w.#high_row then w
  else
    let best = if row > w.#high_row + 1 then prefer t w w.#high_row row else w in
    #{ best with high_row = row }

let rec scan_spells t stop w j =
  if j = stop then w else scan_spells t stop (visit t w j) (j + 1)

let rec spells t w row bits =
  let l = t.levels.(bits) and i = row lsr bits in
  let high = value t w.#high_row in
  if Float.Array.get l.highs i < high then w
  else if bits = block_bits then scan_spells t (row + block) w row
  else if Float.Array.get t.levels.(bits - 1).highs (2 * i) < high then
    spells t w (row + (1 lsl (bits - 1))) (bits - 1)
  else
    let left = spells t w row (bits - 1) in
    let best = prefer t left l.starts.(i) l.ends.(i) in
    #{ best with high_row = l.peaks.(i) }

let summarize t row =
  let l = t.levels.(block_bits) and i = row lsr block_bits in
  reserve l block_bits i;
  let low = ref infinity and peak = ref row and drop = ref 0. in
  for j = row to row + block - 1 do
    let v = value t j in
    if v < !low then low := v;
    if v >= value t !peak then peak := j;
    drop := Float.max !drop (value t !peak -. v)
  done;
  Float.Array.set l.lows i !low;
  Float.Array.set l.highs i (value t !peak);
  Float.Array.set l.drops i !drop;
  l.peaks.(i) <- !peak

(* Rounded subtraction is monotone in each operand, so the extreme pair
   gives the right drop, even for fractions. A less extreme pair can round
   to the same drop earlier. Find the first such row by descent below. *)
let combine t bits i =
  let l = t.levels.(bits) and child = t.levels.(bits - 1) in
  reserve l bits i;
  let a = 2 * i and b = 2 * i + 1 in
  let left = Float.Array.get child.highs a and right = Float.Array.get child.highs b in
  let low = Float.Array.get child.lows b in
  let inside = Float.max (Float.Array.get child.drops a) (Float.Array.get child.drops b) in
  Float.Array.set l.lows i (Float.min (Float.Array.get child.lows a) low);
  Float.Array.set l.highs i (Float.max left right);
  Float.Array.set l.drops i (Float.max inside (left -. low));
  l.peaks.(i) <- child.peaks.(if left > right then a else b);
  let w = spells t (begin_at child.peaks.(a)) (b lsl (bits - 1)) (bits - 1) in
  l.starts.(i) <- w.#start;
  l.ends.(i) <- w.#finish

let put column i v =
  Column.reserve column (i + 1);
  Column.set column i (Float_u.to_float v)

let[@zero_alloc] record t ~time values =
  if Array.length values <> parts t then invalid_arg "Curve.record: one number per part";
  let total = ref 0. in
  for p = 0 to parts t - 1 do
    let v = values.(p) in
    if not (Float.abs v <= 1e100) then invalid_arg "Curve.record: part out of range";
    total := !total +. v
  done;
  if not (Float.abs !total <= 1e100) then invalid_arg "Curve.record: profit out of range";
  if not (Float.is_finite time) then invalid_arg "Curve.record: time out of range";
  let i = t.length in
  if i = max_int then invalid_arg "Curve.record: full";
  if i > 0 && time < Column.get t.times (i - 1) then invalid_arg "Curve.record: time went backwards";
  put t.times i (Float_u.of_float time);
  put t.totals i (Float_u.of_float !total);
  for p = 0 to parts t - 1 do put t.parts.(p) i (Float_u.of_float values.(p)) done;
  let n = i + 1 in
  if n land (block - 1) = 0 then begin
    summarize t (n - block);
    let entries = ref (n lsr block_bits) and bits = ref block_bits in
    while !entries land 1 = 0 do
      entries := !entries lsr 1;
      incr bits;
      combine t !bits (!entries - 1)
    done
  end;
  t.length <- n

let read t column row =
  if row < 0 || row >= t.length then invalid_arg "Curve: no such row";
  Float_u.of_float (Column.get column row)

let time t row = read t t.times row
let total t row = read t t.totals row

let part t ~part row =
  if part < 0 || part >= parts t then invalid_arg "Curve.part: no such part";
  read t t.parts.(part) row

let[@zero_alloc] row_at t ~time =
  if Float.is_nan time then invalid_arg "Curve.row_at: NaN";
  let lo = ref 0 and hi = ref t.length in
  while !lo < !hi do
    let mid = !lo + ((!hi - !lo) lsr 1) in
    if Column.get t.times mid <= time then lo := mid + 1 else hi := mid
  done;
  !lo - 1

let check t first last = if first < 0 || last < first || last >= t.length then invalid_arg "Curve: no such stretch"

(* Take the largest aligned run that fits, or one row at a ragged edge.
   Start at the previous width: widths first climb, then only shrink. *)
let width row stop previous =
  let left = stop - row in
  if row land (block - 1) <> 0 || left < block then 0
  else begin
    let bits = ref (Int.max block_bits previous) in
    while 1 lsl !bits > left do decr bits done;
    while row land (1 lsl !bits) = 0 && 1 lsl !bits <= left / 2 do incr bits done;
    !bits
  end

let[@zero_alloc] range t ~first ~last =
  check t first last;
  let low = ref infinity and high = ref neg_infinity in
  let row = ref first and bits = ref 0 in
  while !row <= last do
    bits := width !row (last + 1) !bits;
    if !bits = 0 then begin
      let v = value t !row in
      if v < !low then low := v;
      if v > !high then high := v
    end
    else begin
      let l = t.levels.(!bits) and i = !row lsr !bits in
      low := Float.min !low (Float.Array.get l.lows i);
      high := Float.max !high (Float.Array.get l.highs i)
    end;
    row := !row + (1 lsl !bits)
  done;
  #{ low = Float_u.of_float !low; high = Float_u.of_float !high }

let rec walk_spells t last w row previous =
  if row > last then w
  else
    let bits = width row (last + 1) previous in
    let w = if bits = 0 then visit t w row else spells t w row bits in
    walk_spells t last w (row + (1 lsl bits)) bits

let[@zero_alloc] longest_below t ~first ~last =
  check t first last;
  let w = walk_spells t last (begin_at first) first 0 in
  let best = if w.#high_row < last then prefer t w w.#high_row last else w in
  if best.#start < 0 then #{ from = first; until = first; over = true }
  else #{ from = best.#start; until = best.#finish; over = best.#start <> w.#high_row }

let[@inline] drop_in t peak row bits =
  let high = value t peak in
  if bits = 0 then high -. value t row
  else
    let l = t.levels.(bits) and i = row lsr bits in
    Float.max (Float.Array.get l.drops i) (high -. Float.Array.get l.lows i)

let[@inline] next_peak t peak row bits =
  if bits = 0 then (if value t row >= value t peak then row else peak)
  else
    let l = t.levels.(bits) and i = row lsr bits in
    if Float.Array.get l.highs i >= value t peak then l.peaks.(i) else peak

(* Remember the first winning run and the high on entry. Only that run
   needs to be opened, however many times the record was broken. *)
type winner = #{ amount : float#; incoming : int; row : int; bits : int }

let rec biggest t last peak row previous best =
  if row > last then best
  else
    let bits = width row (last + 1) previous in
    let drop = drop_in t peak row bits in
    let best =
      if drop > Float_u.to_float best.#amount then #{ amount = Float_u.of_float drop; incoming = peak; row; bits }
      else best
    in
    biggest t last (next_peak t peak row bits) (row + (1 lsl bits)) bits best

(* The chosen run contains a witness, so both leaf scans stop within
   reserved rows. In locate the witness is the first matching trough,
   in first_back it is the first row at or above the target. *)
let rec locate t amount peak row bits =
  if bits <= block_bits then begin
    let p = ref peak and i = ref row in
    while value t !p -. value t !i < Float_u.to_float amount do
      if value t !i >= value t !p then p := !i;
      incr i
    done;
    #(!p, !i)
  end
  else
    let half = bits - 1 in
    if drop_in t peak row half >= Float_u.to_float amount then locate t amount peak row half
    else locate t amount (next_peak t peak row half) (row + (1 lsl half)) half

let rec first_back t target row bits =
  if bits <= block_bits then begin
    let i = ref row in
    while value t !i < Float_u.to_float target do incr i done;
    !i
  end
  else
    let half = bits - 1 in
    if Float.Array.get t.levels.(half).highs (row lsr half) >= Float_u.to_float target then first_back t target row half
    else first_back t target (row + (1 lsl half)) half

let rec recovery t target last row previous =
  if row > last then -1
  else
    let bits = width row (last + 1) previous in
    let top = if bits = 0 then value t row else Float.Array.get t.levels.(bits).highs (row lsr bits) in
    if top >= Float_u.to_float target then first_back t target row bits
    else recovery t target last (row + (1 lsl bits)) bits

let[@zero_alloc] worst_fall t ~first ~last =
  check t first last;
  let initial = #{ amount = #0.; incoming = first; row = first; bits = 0 } in
  let #{ amount = drop; incoming; row; bits } = biggest t last first first 0 initial in
  if Float_u.to_float drop = 0. then #{ drop; peak = first; trough = first; back = first }
  else
    let #(peak, trough) = locate t drop incoming row bits in
    #{ drop; peak; trough; back = recovery t (Float_u.of_float (value t peak)) last (trough + 1) 0 }
