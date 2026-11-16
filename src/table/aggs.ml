(* A group's values for slot s sit in one array, six to a (group, slot):
   at [((g * slots) + s) * 6 + k] for k = sum, n (non-nan count), wsum,
   wv (weighted sum), min, max. A row's cached contribution sits at
   [r * slots + s] in [v] (its value) and [w] (its weight), [nan] if none. *)

let sum = 0
let n = 1
let wsum = 2
let wv = 3
let min = 4
let max = 5
let fields = 6

type t = {
  cols : Schema.column array;
  aggs : Schema.agg option array;
  slot_of : int array; (* column -> slot, -1 *)
  mutable slots : int;
  mutable field : int array; (* slot -> numeric field, -1 *)
  mutable weight : int array; (* slot -> weight field, -1 *)
  mutable v : Float.Array.t;
  mutable w : Float.Array.t;
  mutable acc : Float.Array.t;
  mutable last_ : int array;
  mutable dirty_ : int array;
  mutable rows : int;
  mutable groups : int;
}

let empty = Float.Array.make 0 0.

let create cols =
  let nc = Array.length cols in
  { cols; aggs = Array.make nc None; slot_of = Array.make nc (-1); slots = 0; field = [||]; weight = [||];
    v = empty; w = empty; acc = empty; last_ = [||]; dirty_ = [||]; rows = 0; groups = 0 }

let agg t c = t.aggs.(c)
let[@inline] dirty t g = Array.unsafe_get t.dirty_ g = 1
let last t g = t.last_.(g)
let[@inline] at t g s k = ((((g * t.slots) + s) * fields) + k)
let num_field (c : Schema.column) = match c.field with Num f -> f | Str _ -> -1

let iter_inputs t f =
  Array.iteri (fun c a -> match a with None -> () | Some (Schema.Wmean w) -> f c; f w | Some _ -> f c) t.aggs

(* ---- Storage (slow paths) ---- *)

let floats a n =
  let b = Float.Array.make (Int.max 1 n) 0. in
  Float.Array.blit a 0 b 0 (Int.min n (Float.Array.length a));
  b

let ints a n =
  let b = Array.make n 0 in
  Array.blit a 0 b 0 (Int.min n (Array.length a));
  b

let size_rows t rows =
  t.v <- floats t.v (rows * t.slots);
  t.w <- floats t.w (rows * t.slots);
  t.rows <- rows

let size_groups t groups =
  t.acc <- floats t.acc (groups * t.slots * fields);
  t.last_ <- ints t.last_ groups;
  t.dirty_ <- ints t.dirty_ groups;
  t.groups <- groups

(* Growth by half again of whichever is short: rare, hence assumed
   allocation-free. *)
let[@zero_alloc assume] [@inline never] grow t rows groups =
  if rows > t.rows then size_rows t (Int.max rows (t.rows * 3 / 2));
  if groups > t.groups then size_groups t (Int.max groups (t.groups * 3 / 2))

let[@zero_alloc] reserve t ~rows ~groups = if rows > t.rows || groups > t.groups then grow t rows groups
let columns t =
  let all = List.init (Array.length t.aggs) Fun.id in
  Array.of_list (List.filter (fun c -> Option.is_some t.aggs.(c)) all)

let weight_field t c = match t.aggs.(c) with Some (Wmean w) -> num_field t.cols.(w) | _ -> -1

let configure t aggs =
  let fits c = function None -> true | Some a -> Schema.agg_fits t.cols c a in
  Array.iteri (fun c a -> if not (fits c a) then invalid_arg ("Aggs.configure: " ^ t.cols.(c).name)) aggs;
  Array.blit aggs 0 t.aggs 0 (Array.length aggs);
  let cs = columns t in
  Array.fill t.slot_of 0 (Array.length t.slot_of) (-1);
  Array.iteri (fun s c -> t.slot_of.(c) <- s) cs;
  t.slots <- Array.length cs;
  t.field <- Array.map (fun c -> num_field t.cols.(c)) cs;
  t.weight <- Array.map (weight_field t) cs;
  size_rows t t.rows;
  size_groups t t.groups

(* ---- Rows in and out ---- *)

let[@zero_alloc] clear_extremes t g =
  for s = 0 to t.slots - 1 do
    Float.Array.unsafe_set t.acc (at t g s min) Float.infinity;
    Float.Array.unsafe_set t.acc (at t g s max) Float.neg_infinity
  done;
  Array.unsafe_set t.last_ g (-1)

let[@zero_alloc] clear t g =
  for i = at t g 0 0 to at t g t.slots 0 - 1 do
    Float.Array.unsafe_set t.acc i 0.
  done;
  clear_extremes t g;
  Array.unsafe_set t.dirty_ g 0

let[@inline always] read src f r = if f >= 0 then Source.num src f r else Float.nan

let[@zero_alloc] [@inline] take t src r =
  for s = 0 to t.slots - 1 do
    Float.Array.unsafe_set t.v ((r * t.slots) + s) (read src (Array.unsafe_get t.field s) r);
    Float.Array.unsafe_set t.w ((r * t.slots) + s) (read src (Array.unsafe_get t.weight s) r)
  done

let[@inline always] get t i = Float.Array.unsafe_get t.acc i
let[@inline always] bump t i d = Float.Array.unsafe_set t.acc i (get t i +. d)

(* Add ([d] = 1.) or take out ([d] = -1.) row [r]'s value for slot [s]. *)
let[@inline always] sums t g s r d =
  let x = Float.Array.unsafe_get t.v ((r * t.slots) + s) and w = Float.Array.unsafe_get t.w ((r * t.slots) + s) in
  bump t (at t g s sum) (d *. x);
  bump t (at t g s n) d;
  if w = w then (bump t (at t g s wsum) (d *. w); bump t (at t g s wv) (d *. w *. x))

let[@inline always] value_of t r s = Float.Array.unsafe_get t.v ((r * t.slots) + s)

let[@zero_alloc] [@inline] add t r g =
  if Array.unsafe_get t.last_ g < r then Array.unsafe_set t.last_ g r;
  for s = 0 to t.slots - 1 do
    let x = value_of t r s in
    if x = x then begin
      sums t g s r 1.;
      if x < get t (at t g s min) then Float.Array.unsafe_set t.acc (at t g s min) x;
      if x > get t (at t g s max) then Float.Array.unsafe_set t.acc (at t g s max) x
    end
  done

(* Min, max and last can't be undone: a leaving extreme marks the group. *)
let[@zero_alloc] [@inline] remove t r g =
  if Array.unsafe_get t.last_ g = r then Array.unsafe_set t.dirty_ g 1;
  for s = 0 to t.slots - 1 do
    let x = value_of t r s in
    if x = x then begin
      sums t g s r (-1.);
      if x <= get t (at t g s min) || x >= get t (at t g s max) then Array.unsafe_set t.dirty_ g 1
    end
  done

(* ---- Reading ---- *)

let settle t g iter =
  clear_extremes t g;
  iter (fun r ->
      t.last_.(g) <- Int.max t.last_.(g) r;
      for s = 0 to t.slots - 1 do
        let x = value_of t r s in
        Float.Array.set t.acc (at t g s min) (Float.min_num (get t (at t g s min)) x);
        Float.Array.set t.acc (at t g s max) (Float.max_num (get t (at t g s max)) x)
      done);
  t.dirty_.(g) <- 0

let value t src ~group ~col ~count =
  let k field = get t (at t group t.slot_of.(col) field) in
  let if_any m x = if m <> 0. then x else Float.nan in
  match t.aggs.(col) with
  | None -> Float.nan
  | Some Count -> Float.of_int count
  | Some Sum -> k sum
  | Some Mean -> if_any (k n) (k sum /. k n)
  | Some (Wmean _) -> if_any (k wsum) (k wv /. k wsum)
  | Some Min -> if_any (k n) (k min)
  | Some Max -> if_any (k n) (k max)
  | Some Last -> if t.last_.(group) >= 0 then read src (num_field t.cols.(col)) t.last_.(group) else Float.nan
