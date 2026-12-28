open Md

(* Each level is a ring of at most cap / 2^k + 2 groups: enough for
   both partial ends. Physical group numbers survive prepends. A slot
   belongs to [key] and covers prices [0, rows); [left] identifies a
   partial group whose oldest bars may have expired. Missing slots read
   as a shared blank column. A write invalidates only its ancestors. *)
let cap = 50_000

type slot = {
  mutable key : int;
  mutable left : int;
  mutable version : int;
  mutable peak : int;
  data : Bytes.t;
}

type t = {
  bars : Bars.t;
  tick : float;
  row0 : int;
  rows : int;
  levels : slot or_null array array;
  blank : slot;
  latest : int array;
  mutable last : int;
  mutable version : int;
}

let create ~tick ~row0 ~rows bars =
  if not (tick > 0. && Float.is_finite tick) || rows < 1 || rows > 8192
     || row0 < -(max_int lsr 2) || row0 > (max_int lsr 2) - rows + 1
  then invalid_arg "Book.create";
  let blank = { key = min_int; left = min_int; version = 0; peak = 0; data = Bytes.make rows '\000' } in
  { bars; tick; row0; rows; blank; levels = Array.make (Sys.int_size - 1) [||];
    latest = Grow.ints rows; last = min_int; version = 0 }

let bars t = t.bars
let length t = Bars.length t.bars
let first t = Int.max 0 (length t - cap)
let origin t = Bars.origin t.bars
let rows t = t.rows
let tick t = t.tick
let row0 t = t.row0
let left t = first t + origin t
let right t = length t + origin t - 1
let index a j = let n = Array.length a in ((j mod n) + n) mod n

let entries t k =
  if k < 0 || k >= Array.length t.levels then invalid_arg "Book: invalid level";
  (left t asr k, (right t asr k) + 1)

(* The only allocations are growing a level directory or adding a column
   to its ring for the first time. Expired slots reuse their buffers. *)
let[@zero_alloc assume] [@inline never] grow t k j =
  if Array.length t.levels.(k) = 0 then t.levels.(k) <- Array.make ((cap lsr k) + 2) Null;
  let a = t.levels.(k) in
  let s = { t.blank with data = Bytes.copy t.blank.data } in
  a.(index a j) <- This s;
  s

let[@inline] lookup t k j =
  let a = t.levels.(k) in
  if Array.length a = 0 then Null else a.(index a j)

let[@zero_alloc] writable t k j =
  let s = match lookup t k j with Null -> grow t k j | This s -> s in
  if s.key <> j then begin
    s.key <- j;
    s.peak <- 0;
    if k = 0 then Bytes.fill s.data 0 t.rows '\000'
  end;
  s

let touch t (s : slot) =
  t.version <- t.version + 1;
  s.version <- t.version

(* Four steps per doubling cover even 62-bit lot counts. *)
let[@inline] encode n = if n = 0 then 0 else 1 + int_of_float (4. *. Float.log2 (float_of_int n))

let[@inline always] snapshot t i source lots =
  if i < first t || i >= length t then invalid_arg "Book.record_at";
  let j = i + origin t in
  let s = writable t 0 j in
  let live = j >= t.last in
  if live then t.last <- j;
  let changed = ref false in
  for r = 0 to t.rows - 1 do
    let n = lots t source r in
    if live then t.latest.(r) <- n;
    let b = encode (abs n) in
    if b > Char.code (Bytes.get s.data r) then begin
      Bytes.set s.data r (Char.chr b);
      s.peak <- Int.max s.peak b;
      changed := true
    end
  done;
  if !changed then begin
    touch t s;
    for k = 1 to Array.length t.levels - 1 do
      let g = j asr k in
      match lookup t k g with
      | This group when group.key = g -> group.key <- min_int
      | _ -> ()
    done
  end

let[@zero_alloc] record_at t ~i depth =
  snapshot t i depth (fun t depth r ->
      let price = t.row0 + r in
      let bid = Depth.size depth Bid price and ask = Depth.size depth Ask price in
      if bid >= ask then bid else -ask)

let[@zero_alloc] record_rows t lots =
  if Array.length lots <> t.rows then invalid_arg "Book.record_rows";
  for r = 0 to t.rows - 1 do
    if lots.(r) = min_int then invalid_arg "Book.record_rows"
  done;
  snapshot t (length t - 1) lots (fun _ a r -> a.(r))

let[@zero_alloc] record t depth = record_at t ~i:(length t - 1) depth

let latest t r =
  if r < 0 || r >= t.rows then invalid_arg "Book.latest";
  if t.last = right t then t.latest.(r) else 0

let raw t j =
  match lookup t 0 j with This s when s.key = j -> s | _ -> t.blank

let has_depth t i = i >= first t && i < length t && raw t (origin t + i) != t.blank

let depth t i r =
  if i < first t || i >= length t || r < 0 || r >= t.rows then 0
  else Char.code (Bytes.get (raw t (origin t + i)).data r)

(* A new right edge can only add blank bars until a write invalidates
   the path to the root. A moving left edge can remove a maximum. *)
let rec read t k j =
  if k = 0 then raw t j
  else
    let lo = Int.max (left t) (j lsl k) in
    match lookup t k j with
    | This s when s.key = j && s.left = lo -> s
    | _ ->
        let a = read t (k - 1) (lo asr (k - 1)) in
        let z = Int.min (right t asr (k - 1)) (2 * j + 1) in
        let b = read t (k - 1) z in
        let s = writable t k j in
        touch t s;
        s.left <- lo;
        s.peak <- Int.max a.peak b.peak;
        for r = 0 to t.rows - 1 do
          let x = Bytes.get a.data r and y = Bytes.get b.data r in
          Bytes.set s.data r (if Char.code x >= Char.code y then x else y)
        done;
        s

let prepare t k =
  let a, b = entries t k in
  for j = a to b - 1 do ignore (read t k j : slot) done

let get t k j =
  let a, b = entries t k in
  if j < a || j >= b then invalid_arg "Book.column";
  read t k j

let column t ~k ~j = (get t k j).data
let version t ~k ~j = (get t k j).version

let peak t ~k ~j0 ~j1 =
  let a, b = entries t k and p = ref 0 in
  for j = Int.max a j0 to Int.min (b - 1) j1 do p := Int.max !p (read t k j).peak done;
  !p
