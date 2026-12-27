(* A group's values for slot s sit in one array, [fields] to a (group,
   slot), at [((g * slots) + s) * fields + k]. Sums are compensated
   (Neumaier): field k holds the sum and k + 1 the rounding error so far, so
   adding and then removing a large value gives back the small ones. A row's
   cached contribution sits at [r * slots + s] in [v] (its value) and [w]
   (its weight), [nan] if none. Rows and groups are reserved before
   placement, slot arrays rebuilt together on configuration. All flat
   offsets fit because the full products are checked before growth.

   The min or max a slot shows keeps how many rows hold it. When that falls to
   zero the extreme is vacated: still a bound, but maybe not attained. A
   value at least as extreme arriving makes it exact again; otherwise
   [settle] recomputes the group when it is next read. Last works the same
   way: [last.(g) < 0] is vacated, the old last row being [-2 - last.(g)].
   [churn.(g)] counts removals since the group was last exact. *)

let sum = 0 (* and its error, 1 *)
let n = 2
let wsum = 3 (* 4 *)
let wv = 5 (* 6 *)
let wn = 7
let min = 8 (* and how many rows hold it, 9 *)
let max = 10 (* 11 *)
let fields = 12
let poisoned = 1 lsl 29

type t = {
  cols : Schema.column array;
  aggs : Schema.agg option array;
  slot_of : int array; (* column -> slot, -1 *)
  mutable slots : int;
  mutable field : int array; (* slot -> numeric field, -1 *)
  mutable weight : int array; (* slot -> weight field, -1 *)
  mutable extreme : int array; (* slot -> [min], [max] or -1: the one shown *)
  mutable has_last : bool;
  mutable v : Float.Array.t;
  mutable w : Float.Array.t;
  mutable acc : Float.Array.t;
  mutable last : int array;
  mutable churn : int array;
  mutable rows : int;
  mutable groups : int;
}

let create cols =
  let empty = Float.Array.create 0 in
  let nc = Array.length cols in
  { cols; aggs = Array.make nc None; slot_of = Array.make nc (-1); slots = 0; field = [||]; weight = [||];
    extreme = [||]; has_last = false; v = empty; w = empty; acc = empty; last = [||]; churn = [||]; rows = 0;
    groups = 0 }

let agg t c = t.aggs.(c)
let[@inline] at t g s k = (((g * t.slots) + s) * fields) + k
let num_field (c : Schema.column) = match c.field with Num f -> f | Str _ -> -1

let iter_inputs t f =
  Array.iteri (fun c a -> match a with None -> () | Some (Schema.Wmean w) -> f c; f w | Some _ -> f c) t.aggs

(* ---- Storage: growth by half again, through [Grow] ---- *)

let[@inline always] resize a n =
  let n = Int.max 1 n in
  Grow.floats_keep a (Int.min n (Float.Array.length a)) n

let[@inline always] check_size rows slots width =
  if slots > 0 && rows > Sys.max_floatarray_length / width / slots then invalid_arg "Aggs: too many cells"

let[@zero_alloc] size_rows t rows =
  check_size rows t.slots 1;
  t.v <- resize t.v (rows * t.slots);
  t.w <- resize t.w (rows * t.slots);
  t.rows <- rows

let[@zero_alloc] size_groups t groups =
  check_size groups t.slots fields;
  t.acc <- resize t.acc (groups * t.slots * fields);
  t.last <- Grow.ints_keep t.last groups ~fill:(-1);
  t.churn <- Grow.ints_keep t.churn groups ~fill:0;
  t.groups <- groups

(* Only the short ones: the rows may be 100,000, not to be copied. *)
let[@zero_alloc] [@inline never] grow t rows groups =
  if rows > t.rows then size_rows t (Grow.next ~have:t.rows ~need:rows);
  if groups > t.groups then size_groups t (Grow.next ~have:t.groups ~need:groups)

let[@zero_alloc] reserve t ~rows ~groups = if rows > t.rows || groups > t.groups then grow t rows groups

let columns t = List.filter (fun c -> Option.is_some t.aggs.(c)) (List.init (Array.length t.aggs) Fun.id)
let weight_field t c = match t.aggs.(c) with Some (Wmean w) -> num_field t.cols.(w) | _ -> -1
let extreme_of t c = match t.aggs.(c) with Some Min -> min | Some Max -> max | _ -> -1

let configure t aggs =
  let fits c = function None -> true | Some a -> Schema.agg_fits t.cols c a in
  Array.iteri (fun c a -> if not (fits c a) then invalid_arg ("Aggs.configure: " ^ t.cols.(c).name)) aggs;
  let slots = Array.fold_left (fun n a -> if Option.is_some a then n + 1 else n) 0 aggs in
  check_size t.rows slots 1;
  check_size t.groups slots fields;
  Array.blit aggs 0 t.aggs 0 (Array.length aggs);
  let cs = Array.of_list (columns t) in
  Array.fill t.slot_of 0 (Array.length t.slot_of) (-1);
  Array.iteri (fun s c -> t.slot_of.(c) <- s) cs;
  t.slots <- Array.length cs;
  t.field <- Array.map (fun c -> num_field t.cols.(c)) cs;
  t.weight <- Array.map (weight_field t) cs;
  t.extreme <- Array.map (extreme_of t) cs;
  t.has_last <- Array.exists (function Some Schema.Last -> true | _ -> false) aggs;
  size_rows t t.rows;
  size_groups t t.groups

(* ---- Rows in and out ---- *)

let[@inline always] get t i = Float.Array.unsafe_get t.acc i
let[@inline always] set t i x = Float.Array.unsafe_set t.acc i x
let[@inline always] bump t i d = set t i (get t i +. d)
let[@inline always] finite x = x -. x = 0.

let[@zero_alloc] clear t g =
  for s = 0 to t.slots - 1 do
    for k = 0 to fields - 1 do
      set t (at t g s k) 0.
    done;
    set t (at t g s min) Float.infinity;
    set t (at t g s max) Float.neg_infinity
  done;
  Array.unsafe_set t.last g (-1);
  Array.unsafe_set t.churn g 0

let[@inline always] read src f r = if f >= 0 then Source.unsafe_num src f r else Float.nan

let[@zero_alloc] [@inline] take t src r =
  for s = 0 to t.slots - 1 do
    Float.Array.unsafe_set t.v ((r * t.slots) + s) (read src (Array.unsafe_get t.field s) r);
    Float.Array.unsafe_set t.w ((r * t.slots) + s) (read src (Array.unsafe_get t.weight s) r)
  done

(* Neumaier's sum: [i] the sum, [i + 1] the error. Skipped once infinite. *)
let[@inline always] kadd t i x =
  let s = get t i in
  let u = s +. x in
  if finite u then bump t (i + 1) (if Float.abs s >= Float.abs x then s -. u +. x else x -. u +. s);
  set t i u

let[@inline always] sums t i x w d =
  kadd t (i + sum) (d *. x);
  bump t (i + n) d;
  if w = w then (kadd t (i + wsum) (d *. w); kadd t (i + wv) (d *. w *. x); bump t (i + wn) d)

(* A value at least as extreme as the bound makes it exact again. *)
let[@inline always] reach t i k x better =
  if better x (get t (i + k)) then (set t (i + k) x; set t (i + k + 1) 1.)
  else if x = get t (i + k) then bump t (i + k + 1) 1.

let[@inline always] lt (a : float) b = a < b
let[@inline always] gt (a : float) b = a > b
let[@inline always] value_of t a r s = Float.Array.unsafe_get a ((r * t.slots) + s)

let[@zero_alloc] [@inline] add t r g =
  let l = Array.unsafe_get t.last g in
  if r >= (if l >= 0 then l else -2 - l) then Array.unsafe_set t.last g r;
  for s = 0 to t.slots - 1 do
    let x = value_of t t.v r s and i = at t g s 0 in
    if x = x then begin
      sums t i x (value_of t t.w r s) 1.;
      let k = Array.unsafe_get t.extreme s in
      if k = min then reach t i min x lt else if k = max then reach t i max x gt
    end
  done

let[@zero_alloc] [@inline] remove t r g =
  if Array.unsafe_get t.last g = r then Array.unsafe_set t.last g (-2 - r);
  let churn = ref (Array.unsafe_get t.churn g + 1) in
  for s = 0 to t.slots - 1 do
    let x = value_of t t.v r s and w = value_of t t.w r s and i = at t g s 0 in
    if x = x then begin
      sums t i x w (-1.);
      (* A finite input can also leave an overflowed accumulator behind.
         Subtraction cannot recover it. Rebuild on the next read. *)
      if not (finite (get t (i + sum)))
         || (w = w && (not (finite (get t (i + wsum))) || not (finite (get t (i + wv)))))
      then churn := poisoned;
      let k = Array.unsafe_get t.extreme s in
      if k >= 0 && x = get t (i + k) then bump t (i + k + 1) (-1.)
    end
  done;
  Array.unsafe_set t.churn g !churn

(* ---- Reading ---- *)

let vacated t g s =
  let k = Array.unsafe_get t.extreme s and i = at t g s 0 in
  k >= 0 && get t (i + n) > 0. && get t (i + k + 1) = 0.

let stale t g ~count =
  count > 0
  && (Array.unsafe_get t.churn g > count
     || (t.has_last && Array.unsafe_get t.last g < 0)
     || List.exists (vacated t g) (List.init t.slots Fun.id))

let settle t g iter =
  clear t g;
  iter (fun r -> add t r g)

let value t src ~group ~col ~count =
  let k f = get t (at t group t.slot_of.(col) f) in
  let ks f = k f +. k (f + 1) in
  let if_any m x = if m <> 0. then x else Float.nan in
  match t.aggs.(col) with
  | None -> Float.nan
  | Some Count -> Float.of_int count
  | Some Sum -> ks sum
  | Some Mean -> if_any (k n) (ks sum /. k n)
  | Some (Wmean _) -> if_any (k wn) (if_any (ks wsum) (ks wv /. ks wsum))
  | Some Min -> if_any (k n) (k min)
  | Some Max -> if_any (k n) (k max)
  | Some Last -> if t.last.(group) >= 0 then read src (num_field t.cols.(col)) t.last.(group) else Float.nan

let last t g = t.last.(g)
