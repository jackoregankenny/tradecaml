open Md

(* Each level is a ring of at most cap / 2^k + 2 groups: enough for
   both partial ends. Physical group numbers survive prepends. A slot
   belongs to [key] and covers prices [0, rows); [left] identifies a
   partial group whose oldest bars may have expired. Missing slots read
   as a shared blank column, and a column shares its bytes until it holds
   an order. A write invalidates only its ancestors. *)
let cap = 50_000

type slot = {
  mutable key : int;
  mutable left : int;
  mutable version : int;
  mutable bright : int;  (* -1 until asked for *)
  mutable data : Bytes.t;
}

type t = {
  bars : Bars.t;
  tick : float;
  row0 : int;
  rows : int;
  levels : slot or_null array array;
  blank : slot;
  latest : int array;
  counts : int array;  (* scratch: rows holding each byte *)
  mutable last : int;
  mutable version : int;
}

let create ~tick ~row0 ~rows bars =
  if not (tick > 0. && Float.is_finite tick) || rows < 1 || rows > 8192
     || row0 < -(max_int lsr 2) || row0 > (max_int lsr 2) - rows + 1
  then invalid_arg "Book.create";
  let blank = { key = min_int; left = min_int; version = 0; bright = 0; data = Bytes.make rows '\000' } in
  { bars; tick; row0; rows; blank; levels = Array.make (Sys.int_size - 1) [||];
    latest = Grow.ints rows; counts = Array.make 256 0; last = min_int; version = 0 }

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

let visible t ~k ~x0 ~x1 =
  let lo = Float.max (float_of_int (first t)) (Float.floor (x0 -. 0.5) +. 1.) in
  let hi = Float.min (float_of_int (length t - 1)) (Float.ceil (x1 +. 0.5) -. 1.) in
  if lo > hi then 0, -1 else (int_of_float lo + origin t) asr k, (int_of_float hi + origin t) asr k

(* The only allocations are growing a level directory, adding a slot to its
   ring and giving it bytes, each once. Expired slots reuse their buffers. *)
let[@zero_alloc assume] [@inline never] grow t k j =
  if Array.length t.levels.(k) = 0 then t.levels.(k) <- Array.make ((cap lsr k) + 2) Null;
  let a = t.levels.(k) in
  let s = { t.blank with key = min_int } in
  a.(index a j) <- This s;
  s

let[@inline] empty t s = s.data == t.blank.data
let[@zero_alloc assume] [@inline never] own t s = s.data <- Bytes.make t.rows '\000'

let[@inline] lookup t k j =
  let a = t.levels.(k) in
  if Array.length a = 0 then Null else a.(index a j)

let[@zero_alloc] writable t k j =
  let s = match lookup t k j with Null -> grow t k j | This s -> s in
  if s.key <> j then begin
    s.key <- j;
    s.bright <- -1;
    if k = 0 && not (empty t s) then Bytes.fill s.data 0 t.rows '\000'
  end;
  s

let touch t (s : slot) =
  t.version <- t.version + 1;
  s.version <- t.version;
  s.bright <- -1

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
      if empty t s then own t s;
      Bytes.set s.data r (Char.chr b);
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
        if not (empty t a && empty t b) then begin
          if empty t s then own t s;
          for r = 0 to t.rows - 1 do
            let x = Bytes.get a.data r and y = Bytes.get b.data r in
            Bytes.set s.data r (if Char.code x >= Char.code y then x else y)
          done
        end
        else if not (empty t s) then Bytes.fill s.data 0 t.rows '\000';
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

(* The [n]th largest byte counted, from zero. *)
let largest counts n =
  let b = ref 255 and above = ref counts.(255) in
  while !b > 0 && !above <= n do
    decr b;
    above := !above + counts.(!b)
  done;
  !b

(* Real books hold a few huge orders far from the price. Scaled to the
   largest, everything else goes dark. Twelve steps are three doublings. *)
let bright t (s : slot) =
  if empty t s then s.bright <- 0
  else if s.bright < 0 then begin
    Array.fill t.counts 0 256 0;
    for r = 0 to t.rows - 1 do
      let b = Char.code (Bytes.get s.data r) in
      t.counts.(b) <- t.counts.(b) + 1
    done;
    let n = t.rows - t.counts.(0) and largest = largest t.counts in
    s.bright <- Int.min (largest 0) (Int.max (largest (n / 100)) (largest (n / 2) + 12))
  end;
  s.bright

let brightest t ~k ~j0 ~j1 =
  let a, b = entries t k and p = ref 0 in
  for j = Int.max a j0 to Int.min (b - 1) j1 do p := Int.max !p (bright t (read t k j)) done;
  !p
