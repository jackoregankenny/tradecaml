(* Columnar, append-mostly time series.

   x values must be non-decreasing. Alongside the raw columns we keep a
   min/max pyramid over y (see Pyramid), so range extrema are O(log n) and
   appending or editing a point touches O(log n) summaries. *)

let edit_ring = 64

type t = {
  mutable xs : Float.Array.t;
  mutable ys : Float.Array.t;
  mutable len : int;
  pyr : Pyramid.t;  (* min/max over ys *)
  mutable version : int;
  (* Index touched by each of the last [edit_ring] mutations, slot = version
     mod edit_ring, so caches can invalidate only what changed. *)
  edits : int array;
  shared_x : bool;  (* xs is the shared index column (see [indexed]) *)
}

type range = Pyramid.range = { mutable lo : float; mutable hi : float }

let range = Pyramid.range
let grow = Pyramid.grow

let create ?(capacity = 1024) () =
  {
    xs = Float.Array.create capacity;
    ys = Float.Array.create capacity;
    len = 0;
    pyr = Pyramid.create ();
    version = 0;
    edits = Array.make edit_ring 0;
    shared_x = false;
  }

(* One read-only column 0, 1, 2, ... shared by every indexed series, grown
   (replaced) on demand. Series that hold an older, shorter copy keep it. *)
let iota = ref (Float.Array.create 0)

let shared_index n =
  if Float.Array.length !iota < n then iota := Float.Array.init n float_of_int;
  !iota

let indexed ?(capacity = 1024) () =
  {
    xs = shared_index capacity;
    ys = Float.Array.create capacity;
    len = 0;
    pyr = Pyramid.create ();
    version = 0;
    edits = Array.make edit_ring 0;
    shared_x = true;
  }

let length t = t.len
let version t = t.version
let x t i = Float.Array.get t.xs i
let y t i = Float.Array.get t.ys i
let unsafe_x t i = Float.Array.unsafe_get t.xs i
let first_x t = Float.Array.get t.xs 0
let last_x t = Float.Array.get t.xs (t.len - 1)
let last_y t = Float.Array.get t.ys (t.len - 1)

let bump t i =
  t.version <- t.version + 1;
  Array.unsafe_set t.edits (t.version land (edit_ring - 1)) i

(* Lowest index mutated after version [v]: [max_int] if nothing changed,
   0 if too much changed to tell (or [v] is from the future). *)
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

let append t x y =
  if t.shared_x then begin
    if x <> float_of_int t.len then invalid_arg "Series.append: an indexed series takes x = length";
    if t.len >= Float.Array.length t.xs then t.xs <- shared_index (Int.max 64 (2 * t.len))
  end
  else begin
    if t.len > 0 && x < Float.Array.unsafe_get t.xs (t.len - 1) then
      invalid_arg "Series.append: x must be non-decreasing";
    t.xs <- grow t.xs t.len (t.len + 1);
    Float.Array.unsafe_set t.xs t.len x
  end;
  t.ys <- grow t.ys t.len (t.len + 1);
  Float.Array.unsafe_set t.ys t.len y;
  t.len <- t.len + 1;
  Pyramid.appended t.pyr t.ys t.len;
  bump t (t.len - 1)

let set_y t i y =
  if i < 0 || i >= t.len then invalid_arg "Series.set_y";
  Float.Array.unsafe_set t.ys i y;
  Pyramid.changed t.pyr t.ys i;
  bump t i

let set_last t y = set_y t (t.len - 1) y

(* Bulk writes for indexed series: [reserve], write [unsafe_ys] directly,
   then [commit] once. *)
let reserve t n =
  if not t.shared_x then invalid_arg "Series.reserve: indexed series only";
  if Float.Array.length t.xs < n then t.xs <- shared_index (Int.max n (2 * t.len));
  t.ys <- grow t.ys t.len n

let commit t ~from ~len =
  if not t.shared_x || from > t.len || len < t.len || from > len || len > Float.Array.length t.ys
  then invalid_arg "Series.commit";
  t.len <- len;
  if from < len then begin
    Pyramid.rebuild_from t.pyr t.ys len from;
    bump t from
  end

let of_arrays xs ys =
  let n = Float.Array.length xs in
  if Float.Array.length ys <> n then invalid_arg "Series.of_arrays";
  (* Headroom so live appends don't immediately trigger a full copy. *)
  let t = create ~capacity:(Int.max 1024 (n + (n / 8))) () in
  for i = 0 to n - 1 do
    append t (Float.Array.unsafe_get xs i) (Float.Array.unsafe_get ys i)
  done;
  t

(* Extrema of y over raw indices [i, j). Leaves [r] = (inf, -inf) when the
   range holds no finite values. *)
let minmax t i j r = Pyramid.minmax t.pyr t.ys t.len i j r

(* First index in [lo, hi) whose x is >= v, or hi. *)
let lower_bound t v lo hi =
  let lo = ref lo and hi = ref hi in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Float.Array.unsafe_get t.xs mid < v then lo := mid + 1 else hi := mid
  done;
  !lo

(* First index in [lo, hi) whose x is > v, or hi. *)
let upper_bound t v lo hi =
  let lo = ref lo and hi = ref hi in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if Float.Array.unsafe_get t.xs mid <= v then lo := mid + 1 else hi := mid
  done;
  !lo

let nearest t v =
  if t.len = 0 then -1
  else
    let i = lower_bound t v 0 t.len in
    if i = 0 then 0
    else if i = t.len then t.len - 1
    else if v -. unsafe_x t (i - 1) <= unsafe_x t i -. v then i - 1
    else i

(* Bytes held, for memory reporting. *)
let footprint t =
  (8 * ((if t.shared_x then 0 else Float.Array.length t.xs) + Float.Array.length t.ys))
  + Pyramid.footprint t.pyr

let unsafe_xs t = t.xs
let unsafe_ys t = t.ys
