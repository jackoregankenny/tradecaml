(* Columnar OHLCV bars.

   One chunked column per field (see Column), so appending never copies and
   older history goes in front at the cost of the new bars alone. Pyramids
   over high, low and volume give O(log n) range extrema for autoscaling. As
   in Series, every mutation is recorded in a small ring so caches (the
   candle LOD levels) can recompute only what changed. *)

(* All six columns cover [0,len). Append reserves len before writing,
   prepend copies exactly the older length, and of_arrays checks every
   length before its loop. Lower-bound probes are in [lo,hi) within len.
   Masking by edit_ring-1 indexes the power-of-two ring even after wrap. *)
let edit_ring = 64

type t = {
  time : Column.t;
  o : Column.t;
  h : Column.t;
  l : Column.t;
  c : Column.t;
  v : Column.t;
  mutable len : int;
  hp : Pyramid.t;
  lp : Pyramid.t;
  vp : Pyramid.t;
  mutable version : int;
  edits : int array;  (* physical positions; max_int: none (see Series) *)
}

let create () =
  let col () = Column.create () in
  {
    time = col (); o = col (); h = col (); l = col (); c = col (); v = col (); len = 0;
    hp = Pyramid.create (); lp = Pyramid.create (); vp = Pyramid.create ();
    version = 0; edits = Array.make edit_ring 0;
  }

let length t = t.len
let version t = t.version
let origin t = Column.origin t.time
let check t i = if i < 0 || i >= t.len then invalid_arg "index out of bounds"
let[@inline] time t i = check t i; Column.get t.time i
let[@inline] open_ t i = check t i; Column.get t.o i
let[@inline] high t i = check t i; Column.get t.h i
let[@inline] low t i = check t i; Column.get t.l i
let[@inline] close t i = check t i; Column.get t.c i
let[@inline] volume t i = check t i; Column.get t.v i
let first_time t = time t 0
let last_time t = time t (t.len - 1)
let last_close t = close t (t.len - 1)

let bump t p =
  t.version <- t.version + 1;
  Array.unsafe_set t.edits (t.version land (edit_ring - 1)) p

let min_edit_since t v =
  if v = t.version then max_int
  else if v > t.version || t.version - v < 0 || t.version - v > edit_ring then 0
  else begin
    let m = ref max_int in
    for u = v + 1 to t.version do
      let p = Array.unsafe_get t.edits (u land (edit_ring - 1)) in
      if p < !m then m := p
    done;
    if !m = max_int then max_int else !m - origin t
  end

(* Summaries for logical indices [a, b), just written. *)
let touch t a b =
  let org = origin t in
  let lo = org and hi = org + t.len and a = org + a and b = org + b in
  Pyramid.touch t.hp t.h ~lo ~hi a b;
  Pyramid.touch t.lp t.l ~lo ~hi a b;
  Pyramid.touch t.vp t.v ~lo ~hi a b

let[@inline never] reserve t n =
  let reserve c = Column.reserve c n in
  reserve t.time; reserve t.o; reserve t.h; reserve t.l; reserve t.c; reserve t.v

let[@zero_alloc] [@inline] append t ~time ~open_ ~high ~low ~close ~volume =
  let n = t.len in
  if not (Float.is_finite time) || (n > 0 && time <= Column.get t.time (n - 1)) then
    invalid_arg "Bars.append: time must be increasing";
  (* The columns share an origin and chunk size, and bar n - 1 is written:
     bar n needs a new chunk only when it starts one. *)
  if n = 0 || Column.offset t.time (origin t + n) = 0 then reserve t (n + 1);
  Column.set t.time n time;
  Column.set t.o n open_;
  Column.set t.h n high;
  Column.set t.l n low;
  Column.set t.c n close;
  Column.set t.v n volume;
  t.len <- n + 1;
  touch t n (n + 1);
  bump t (origin t + n)

let[@inline] set t i ~open_ ~high ~low ~close ~volume =
  if i < 0 || i >= t.len then invalid_arg "Bars.set";
  Column.set t.o i open_;
  Column.set t.h i high;
  Column.set t.l i low;
  Column.set t.c i close;
  Column.set t.v i volume;
  touch t i (i + 1);
  bump t (origin t + i)

let[@zero_alloc] tick t ~price ~volume =
  if t.len = 0 then invalid_arg "Bars.tick: no bars";
  let i = t.len - 1 in
  (* Written directly rather than through [set], whose float arguments
     would be boxed. *)
  Column.set t.h i (Float.max price (Column.get t.h i));
  Column.set t.l i (Float.min price (Column.get t.l i));
  Column.set t.c i price;
  Column.set t.v i (Column.get t.v i +. volume);
  touch t i (i + 1);
  bump t (origin t + i)

(* Older bars in front: O(k + log n), nothing existing moves. The mutation
   edits no existing bar, so min_edit_since doesn't report it; caches notice
   through [origin] and extend themselves. *)
let prepend t older =
  let k = older.len in
  if k > 0 then begin
    if t.len > 0 && Column.get older.time (k - 1) >= Column.get t.time 0 then
      invalid_arg "Bars.prepend: bars must end before the first bar";
    let front dst src =
      Column.prepend dst k;
      for i = 0 to k - 1 do
        Column.set dst i (Column.get src i)
      done
    in
    front t.time older.time; front t.o older.o; front t.h older.h;
    front t.l older.l; front t.c older.c; front t.v older.v;
    t.len <- t.len + k;
    touch t 0 k;
    bump t max_int
  end

let of_arrays ~time ~open_ ~high ~low ~close ~volume =
  let n = Float.Array.length time in
  List.iter
    (fun a -> if Float.Array.length a <> n then invalid_arg "Bars.of_arrays: lengths differ")
    [ open_; high; low; close; volume ];
  for i = 0 to n - 1 do
    let x = Float.Array.unsafe_get time i in
    if not (Float.is_finite x) || (i > 0 && x <= Float.Array.unsafe_get time (i - 1)) then
      invalid_arg "Bars.append: time must be increasing"
  done;
  let t = create () in
  if n > 0 then begin
    reserve t n;
    (* A new column's origin is 0, so index i is position i, and [from, stop)
       lies in one chunk. A loop with one store per column, not blits: in Node
       those left every later read of the columns about twice as slow. *)
    let from = ref 0 in
    while !from < n do
      let base = !from in
      let stop = Int.min n (base + Column.chunk_size t.time) in
      let ct = Column.chunk t.time base and co = Column.chunk t.o base and ch = Column.chunk t.h base in
      let cl = Column.chunk t.l base and cc = Column.chunk t.c base and cv = Column.chunk t.v base in
      let get = Float.Array.unsafe_get and set = Float.Array.unsafe_set in
      for i = base to stop - 1 do
        let k = i - base in
        set ct k (get time i);
        set co k (get open_ i);
        set ch k (get high i);
        set cl k (get low i);
        set cc k (get close i);
        set cv k (get volume i)
      done;
      from := stop
    done;
    t.len <- n;
    touch t 0 n;
    bump t 0
  end;
  t

let[@zero_alloc] price_range t i j (r : Pyramid.range) =
  let org = origin t in
  let a = org + Int.min t.len (Int.max 0 i) and b = org + Int.max 0 (Int.min t.len j) in
  Pyramid.minmax t.lp t.l a b r;
  let lo = r.lo in
  Pyramid.minmax t.hp t.h a b r;
  r.lo <- lo

let[@zero_alloc] volume_range t i j r =
  let org = origin t in
  Pyramid.minmax t.vp t.v (org + Int.min t.len (Int.max 0 i)) (org + Int.max 0 (Int.min t.len j)) r

let[@inline] index_at_or_after t time =
  let lo = ref 0 and hi = ref t.len in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Column.get t.time mid < time then lo := mid + 1 else hi := mid
  done;
  !lo

let footprint t =
  List.fold_left (fun f c -> f + Column.footprint c) 0 [ t.time; t.o; t.h; t.l; t.c; t.v ]
  + Pyramid.footprint t.hp + Pyramid.footprint t.lp + Pyramid.footprint t.vp

let unsafe_time t = t.time
let unsafe_open t = t.o
let unsafe_high t = t.h
let unsafe_low t = t.l
let unsafe_close t = t.c
let unsafe_volume t = t.v
