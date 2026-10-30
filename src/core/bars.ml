(* Columnar OHLCV bars.

   One Float.Array per field, so hot loops read flat memory. Pyramids over
   high, low and volume give O(log n) range extrema for autoscaling. As in
   Series, every mutation is recorded in a small ring so caches (the candle
   LOD levels) can recompute only what changed. *)

let edit_ring = 64

type t = {
  mutable time : Float.Array.t;
  mutable o : Float.Array.t;
  mutable h : Float.Array.t;
  mutable l : Float.Array.t;
  mutable c : Float.Array.t;
  mutable v : Float.Array.t;
  mutable len : int;
  hp : Pyramid.t;
  lp : Pyramid.t;
  vp : Pyramid.t;
  mutable version : int;
  edits : int array;
}

let create ?(capacity = 1024) () =
  let col () = Float.Array.create capacity in
  {
    time = col (); o = col (); h = col (); l = col (); c = col (); v = col (); len = 0;
    hp = Pyramid.create (); lp = Pyramid.create (); vp = Pyramid.create ();
    version = 0; edits = Array.make edit_ring 0;
  }

let length t = t.len
let version t = t.version
let time t i = Float.Array.get t.time i
let open_ t i = Float.Array.get t.o i
let high t i = Float.Array.get t.h i
let low t i = Float.Array.get t.l i
let close t i = Float.Array.get t.c i
let volume t i = Float.Array.get t.v i
let first_time t = Float.Array.get t.time 0
let last_time t = Float.Array.get t.time (t.len - 1)
let last_close t = Float.Array.get t.c (t.len - 1)

let bump t i =
  t.version <- t.version + 1;
  Array.unsafe_set t.edits (t.version land (edit_ring - 1)) i

let min_edit_since t v =
  if v = t.version then max_int
  else if v > t.version || t.version - v > edit_ring then 0
  else begin
    let m = ref max_int in
    for u = v + 1 to t.version do
      let i = Array.unsafe_get t.edits (u land (edit_ring - 1)) in
      if i < !m then m := i
    done;
    !m
  end

let append t ~time ~open_ ~high ~low ~close ~volume =
  if t.len > 0 && time <= Float.Array.unsafe_get t.time (t.len - 1) then
    invalid_arg "Bars.append: time must be increasing";
  let n = t.len in
  let grow a = Pyramid.grow a n (n + 1) in
  t.time <- grow t.time; t.o <- grow t.o; t.h <- grow t.h;
  t.l <- grow t.l; t.c <- grow t.c; t.v <- grow t.v;
  Float.Array.unsafe_set t.time n time;
  Float.Array.unsafe_set t.o n open_;
  Float.Array.unsafe_set t.h n high;
  Float.Array.unsafe_set t.l n low;
  Float.Array.unsafe_set t.c n close;
  Float.Array.unsafe_set t.v n volume;
  t.len <- n + 1;
  Pyramid.appended t.hp t.h t.len;
  Pyramid.appended t.lp t.l t.len;
  Pyramid.appended t.vp t.v t.len;
  bump t n

let set t i ~open_ ~high ~low ~close ~volume =
  if i < 0 || i >= t.len then invalid_arg "Bars.set";
  Float.Array.unsafe_set t.o i open_;
  Float.Array.unsafe_set t.h i high;
  Float.Array.unsafe_set t.l i low;
  Float.Array.unsafe_set t.c i close;
  Float.Array.unsafe_set t.v i volume;
  Pyramid.changed t.hp t.h i;
  Pyramid.changed t.lp t.l i;
  Pyramid.changed t.vp t.v i;
  bump t i

let tick t ~price ~volume =
  if t.len = 0 then invalid_arg "Bars.tick: no bars";
  let i = t.len - 1 in
  set t i ~open_:(Float.Array.unsafe_get t.o i)
    ~high:(Float.max price (Float.Array.unsafe_get t.h i))
    ~low:(Float.min price (Float.Array.unsafe_get t.l i))
    ~close:price
    ~volume:(Float.Array.unsafe_get t.v i +. volume)

(* Older bars in front. Every column is copied (with fresh headroom) and
   the summaries rebuilt in bulk; the edit is recorded at index 0, so caches
   keyed on this series (candle levels, indicators, LOD) start over. *)
let prepend t older =
  let k = older.len in
  if k > 0 then begin
    if t.len > 0 && Float.Array.get older.time (k - 1) >= Float.Array.get t.time 0 then
      invalid_arg "Bars.prepend: bars must end before the first bar";
    let n = k + t.len in
    let cap = Int.max 1024 (n + (n / 8)) in
    let join a b =
      let c = Float.Array.create cap in
      Float.Array.blit a 0 c 0 k;
      Float.Array.blit b 0 c k t.len;
      c
    in
    t.time <- join older.time t.time; t.o <- join older.o t.o; t.h <- join older.h t.h;
    t.l <- join older.l t.l; t.c <- join older.c t.c; t.v <- join older.v t.v;
    t.len <- n;
    Pyramid.rebuild_from t.hp t.h n 0;
    Pyramid.rebuild_from t.lp t.l n 0;
    Pyramid.rebuild_from t.vp t.v n 0;
    bump t 0
  end

let of_arrays ~time ~open_ ~high ~low ~close ~volume =
  let n = Float.Array.length time in
  List.iter
    (fun a -> if Float.Array.length a <> n then invalid_arg "Bars.of_arrays: lengths differ")
    [ open_; high; low; close; volume ];
  let t = create ~capacity:(Int.max 1024 (n + (n / 8))) () in
  let g a i = Float.Array.unsafe_get a i in
  for i = 0 to n - 1 do
    append t ~time:(g time i) ~open_:(g open_ i) ~high:(g high i) ~low:(g low i) ~close:(g close i)
      ~volume:(g volume i)
  done;
  t

let scratch = Pyramid.range ()

let price_range t i j (r : Pyramid.range) =
  Pyramid.minmax t.lp t.l t.len i j scratch;
  let lo = scratch.lo in
  Pyramid.minmax t.hp t.h t.len i j scratch;
  r.lo <- lo;
  r.hi <- scratch.hi

let volume_range t i j r = Pyramid.minmax t.vp t.v t.len i j r

(* First index whose time is >= [v] (a float record, so the key isn't boxed). *)
let lower_bound t (r : Pyramid.range) =
  let lo = ref 0 and hi = ref t.len in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Float.Array.unsafe_get t.time mid < r.lo then lo := mid + 1 else hi := mid
  done;
  !lo

let key = Pyramid.range ()

let index_at_or_after t time =
  key.lo <- time;
  lower_bound t key

let footprint t =
  (8 * 6 * Float.Array.length t.time)
  + Pyramid.footprint t.hp + Pyramid.footprint t.lp + Pyramid.footprint t.vp

let unsafe_time t = t.time
let unsafe_open t = t.o
let unsafe_high t = t.h
let unsafe_low t = t.l
let unsafe_close t = t.c
let unsafe_volume t = t.v
