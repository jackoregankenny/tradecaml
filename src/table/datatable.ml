(* Datatable: see the interface.

   Every placed source row and every live group header is an entry in one
   [Blocks] sequence, ordered by (group keys outermost first, sort keys,
   source index); a header sorts before everything sharing its key
   prefix, so a group's subtree is contiguous and starts with its header.
   Filtering and collapsing only mark entries invisible.

   Groups form a tree under group 0 (the totals). A group is found from
   (parent, key) in an open-addressing table, and keeps its member count
   (all rows), its count of passing rows, and per aggregated column
   ("slot") the sum, non-nan count, weight and weighted sum, min and max.
   Each row caches the values it contributed (so a changed row can be
   taken out of its old groups after the caller overwrote it). Min, max
   and last can't be undone by subtraction: when the extreme row leaves,
   the group is marked dirty and recomputed when read. *)

type field = Num of int | Str of int

type kind =
  | Text
  | Number of { decimals : int }
  | Price of { tick : float }
  | Change of { decimals : int }
  | Bar of { decimals : int }
  | Spark
  | Custom of string

type column = { name : string; kind : kind; field : field; width : int }
type order = Oldest_first | Newest_first

type pred =
  | Eq of float
  | Lt of float
  | Gt of float
  | Between of float * float
  | One_of of float array
  | Is of string
  | Any_of of string array
  | Contains of string

type dir = Asc | Desc
type agg = Sum | Mean | Wmean of int | Min | Max | Count | Last
type pin = Unpinned | Left | Right
type format = Tsv | Csv

let column ?(width = 10) name kind field = { name; kind; field; width }
let none = max_int

type t = {
  cols : column array;
  src : Source.t;
  newest : bool;
  win : bool;
  b : Blocks.t;
  mutable known : int;
  (* filters and search *)
  filters : pred option array;
  needles : string array;
  mutable active : int array;
  mutable tokens : string array;
  mutable search_s : string;
  text_cols : int array;
  (* sort and grouping *)
  mutable sort_l : (int * dir) list;
  mutable skeys : int array;
  mutable sdirs : int array;
  mutable group_l : int list;
  mutable lcols : int array;
  mutable ldirs : int array;
  mutable nlev : int;
  (* aggregates *)
  aggs : agg option array;
  mutable ns : int;
  mutable slot_f : int array; (* numeric field, -1 for text *)
  mutable slot_w : int array; (* weight field, -1 *)
  col_slot : int array;
  num_used : bool array;
  str_used : bool array;
  (* per row *)
  mutable pass : int array;
  mutable leaf : int array;
  mutable rver : int array;
  mutable cv : Float.Array.t;
  mutable cw : Float.Array.t;
  (* groups *)
  mutable ng : int;
  mutable g_parent : int array;
  mutable g_level : int array;
  mutable g_num : Float.Array.t;
  mutable g_str : string array;
  mutable g_members : int array;
  mutable g_count : int array;
  mutable g_coll : int array;
  mutable g_ver : int array;
  mutable g_last : int array;
  mutable g_dirty : int array;
  mutable a_sum : Float.Array.t;
  mutable a_n : Float.Array.t;
  mutable a_w : Float.Array.t;
  mutable a_wv : Float.Array.t;
  mutable a_min : Float.Array.t;
  mutable a_max : Float.Array.t;
  mutable h : int array;
  (* versions *)
  mutable clock : int;
  mutable layout : int;
  (* flash *)
  fl_t : Column.t array;
  fl_d : Column.t array;
  fl_n : int array;
  (* columns *)
  corder : int array;
  widths : int array;
  pins : pin array;
  hide : bool array;
  mutable disp : int array;
  dpos : int array; (* column -> display position, -1 hidden *)
  (* viewport *)
  mutable top_ : int;
  mutable height_ : int;
  mutable follow_ : bool;
  (* selection: 4 ints per range (entry a, entry b, column a, column b; -1 for whole rows) *)
  mutable cur : int;
  mutable sel : int array;
  mutable nsel : int;
}

let schema t = t.cols
let source t = t.src
let[@inline always] tick t =
  t.clock <- t.clock + 1;
  t.clock

(* ---- Values and comparison ---- *)

let[@inline always] numf t f r = Source.num t.src f r
let[@inline always] strf t f r = Source.text t.src f r
let[@inline always] is_nan (x : float) = x <> x

(* Total order on floats: [d] is 1 ascending, -1 descending; nan last either way. *)
let[@inline always] fcmp d (x : float) (y : float) =
  if x < y then -d
  else if x > y then d
  else if x = y then 0
  else if is_nan x then if is_nan y then 0 else 1
  else -1

let[@zero_alloc] bytes_cmp (a : string) (b : string) =
  let la = String.length a and lb = String.length b in
  let n = Int.min la lb in
  let i = ref 0 in
  while !i < n && Char.equal (String.unsafe_get a !i) (String.unsafe_get b !i) do
    incr i
  done;
  if !i < n then Char.code (String.unsafe_get a !i) - Char.code (String.unsafe_get b !i) else la - lb

let[@zero_alloc] seq (a : string) (b : string) = String.length a = String.length b && bytes_cmp a b = 0

(* Text: by bytes, "" (missing) last either way. *)
let[@zero_alloc] tcmp d (x : string) (y : string) =
  let ex = String.length x = 0 and ey = String.length y = 0 in
  if ex || ey then if ex && ey then 0 else if ex then 1 else -1
  else
    let c = bytes_cmp x y in
    if c < 0 then -d else if c > 0 then d else 0

let[@inline always] feq (x : float) (y : float) = x = y || (is_nan x && is_nan y)

(* The ancestor of group [g] at level [l] (level g >= l). *)
let[@inline always] anc t g l =
  let g = ref g in
  while Array.unsafe_get t.g_level !g > l do
    g := Array.unsafe_get t.g_parent !g
  done;
  !g

let[@inline always] depth t e = if e >= 0 then t.nlev else Array.unsafe_get t.g_level (-1 - e)

(* Compare two entries' keys at grouping level [l] (both have depth >= l). *)
let[@zero_alloc] lcmp t l a b =
  let c = Array.unsafe_get t.cols (Array.unsafe_get t.lcols (l - 1)) in
  let d = Array.unsafe_get t.ldirs (l - 1) in
  match c.field with
  | Num f ->
      let x = if a >= 0 then numf t f a else Float.Array.unsafe_get t.g_num (anc t (-1 - a) l) in
      let y = if b >= 0 then numf t f b else Float.Array.unsafe_get t.g_num (anc t (-1 - b) l) in
      fcmp d x y
  | Str f ->
      let x = if a >= 0 then strf t f a else Array.unsafe_get t.g_str (anc t (-1 - a) l) in
      let y = if b >= 0 then strf t f b else Array.unsafe_get t.g_str (anc t (-1 - b) l) in
      tcmp d x y

let[@zero_alloc] row_cmp t a b =
  let r = ref 0 and k = ref 0 in
  let n = Array.length t.skeys in
  while !r = 0 && !k < n do
    let c = Array.unsafe_get t.cols (Array.unsafe_get t.skeys !k) in
    let d = Array.unsafe_get t.sdirs !k in
    (r :=
       match c.field with
       | Num f -> fcmp d (numf t f a) (numf t f b)
       | Str f -> tcmp d (strf t f a) (strf t f b));
    incr k
  done;
  if !r <> 0 then !r else if t.newest then Int.compare b a else Int.compare a b

let[@zero_alloc] cmp t a b =
  let da = depth t a and db = depth t b in
  let m = Int.min da db in
  let r = ref 0 and l = ref 1 in
  while !r = 0 && !l <= m do
    r := lcmp t !l a b;
    incr l
  done;
  if !r <> 0 then !r
  else if da <> db then if da < db then -1 else 1
  else if a < 0 || b < 0 then Int.compare a b
  else row_cmp t a b

(* ---- Filters ---- *)

let[@zero_alloc] contains (s : string) (n : string) =
  let ls = String.length s and ln = String.length n in
  if ln = 0 then true
  else begin
    let found = ref false and i = ref 0 in
    while (not !found) && !i + ln <= ls do
      let j = ref 0 in
      while !j < ln && Char.equal (Char.lowercase_ascii (String.unsafe_get s (!i + !j))) (String.unsafe_get n !j) do
        incr j
      done;
      if !j = ln then found := true else incr i
    done;
    !found
  end

let[@zero_alloc] pred_ok t c r =
  match Array.unsafe_get t.filters c with
  | None -> true
  | Some p -> (
      match (Array.unsafe_get t.cols c).field with
      | Num f -> (
          let v = numf t f r in
          match p with
          | Eq x -> v = x
          | Lt x -> v < x
          | Gt x -> v > x
          | Between (a, b) -> a <= v && v <= b
          | One_of a ->
              let ok = ref false in
              for i = 0 to Array.length a - 1 do
                if Array.unsafe_get a i = v then ok := true
              done;
              !ok
          | Is _ | Any_of _ | Contains _ -> false)
      | Str f -> (
          let s = strf t f r in
          match p with
          | Is x -> seq s x
          | Any_of a ->
              let ok = ref false in
              for i = 0 to Array.length a - 1 do
                if seq s (Array.unsafe_get a i) then ok := true
              done;
              !ok
          | Contains _ -> contains s (Array.unsafe_get t.needles c)
          | Eq _ | Lt _ | Gt _ | Between _ | One_of _ -> false))

let[@zero_alloc] passes t r =
  let ok = ref true and k = ref 0 in
  let na = Array.length t.active in
  while !ok && !k < na do
    ok := pred_ok t (Array.unsafe_get t.active !k) r;
    incr k
  done;
  let nt = Array.length t.tokens in
  let k = ref 0 in
  while !ok && !k < nt do
    let tok = Array.unsafe_get t.tokens !k in
    let hit = ref false and j = ref 0 in
    while (not !hit) && !j < Array.length t.text_cols do
      (match (Array.unsafe_get t.cols (Array.unsafe_get t.text_cols !j)).field with
      | Str f -> if contains (strf t f r) tok then hit := true
      | Num _ -> ());
      incr j
    done;
    ok := !hit;
    incr k
  done;
  !ok

(* ---- Groups ---- *)

let[@inline always] fhash (x : float) =
  if x = 0. then 0
  else if is_nan x then 1
  else
    let b = Int64.bits_of_float x in
    Int64.to_int b lxor Int64.to_int (Int64.shift_right_logical b 32)

let[@zero_alloc] shash (s : string) =
  let h = ref 0x011c9dc5 in
  for i = 0 to String.length s - 1 do
    h := (!h lxor Char.code (String.unsafe_get s i)) * 0x01000193
  done;
  !h

let[@inline always] mix h parent = ((h lxor (parent * 0x1E3779B1)) * 0x05EBCA6B) lxor (h lsr 13)

let[@zero_alloc] fill_f (a : Float.Array.t) i n v =
  for k = i to i + n - 1 do
    Float.Array.unsafe_set a k v
  done

let[@zero_alloc] reset_group t g =
  Array.unsafe_set t.g_count g 0;
  Array.unsafe_set t.g_last g (-1);
  Array.unsafe_set t.g_dirty g 0;
  let o = g * t.ns in
  fill_f t.a_sum o t.ns 0.;
  fill_f t.a_n o t.ns 0.;
  fill_f t.a_w o t.ns 0.;
  fill_f t.a_wv o t.ns 0.;
  fill_f t.a_min o t.ns Float.infinity;
  fill_f t.a_max o t.ns Float.neg_infinity

let regrow_i (a : int array) n v =
  let b = Array.make n v in
  Array.blit a 0 b 0 (Int.min n (Array.length a));
  b

let regrow_f (a : Float.Array.t) n =
  let b = Float.Array.make n 0. in
  Float.Array.blit a 0 b 0 (Int.min n (Float.Array.length a));
  b

let[@zero_alloc assume] [@inline never] grow_groups t =
  let n = Int.max 16 (2 * Array.length t.g_parent) in
  t.g_parent <- regrow_i t.g_parent n (-1);
  t.g_level <- regrow_i t.g_level n 0;
  t.g_num <- regrow_f t.g_num n;
  t.g_str <-
    (let b = Array.make n "" in
     Array.blit t.g_str 0 b 0 (Array.length t.g_str);
     b);
  t.g_members <- regrow_i t.g_members n 0;
  t.g_count <- regrow_i t.g_count n 0;
  t.g_coll <- regrow_i t.g_coll n 0;
  t.g_ver <- regrow_i t.g_ver n 0;
  t.g_last <- regrow_i t.g_last n (-1);
  t.g_dirty <- regrow_i t.g_dirty n 0;
  let m = n * Int.max 1 t.ns in
  t.a_sum <- regrow_f t.a_sum m;
  t.a_n <- regrow_f t.a_n m;
  t.a_w <- regrow_f t.a_w m;
  t.a_wv <- regrow_f t.a_wv m;
  t.a_min <- regrow_f t.a_min m;
  t.a_max <- regrow_f t.a_max m;
  Blocks.ensure t.b ~rows:0 ~groups:n

let[@zero_alloc] key_hash t parent l r =
  let c = Array.unsafe_get t.cols (Array.unsafe_get t.lcols (l - 1)) in
  match c.field with Num f -> mix (fhash (numf t f r)) parent | Str f -> mix (shash (strf t f r)) parent

let[@zero_alloc] group_hash t g =
  let l = Array.unsafe_get t.g_level g and p = Array.unsafe_get t.g_parent g in
  match (Array.unsafe_get t.cols (Array.unsafe_get t.lcols (l - 1))).field with
  | Num _ -> mix (fhash (Float.Array.unsafe_get t.g_num g)) p
  | Str _ -> mix (shash (Array.unsafe_get t.g_str g)) p

let[@zero_alloc] key_eq t g l r =
  match (Array.unsafe_get t.cols (Array.unsafe_get t.lcols (l - 1))).field with
  | Num f -> feq (Float.Array.unsafe_get t.g_num g) (numf t f r)
  | Str f -> seq (Array.unsafe_get t.g_str g) (strf t f r)

let[@zero_alloc assume] [@inline never] rehash t =
  let n = 2 * Array.length t.h in
  t.h <- Array.make n (-1);
  let mask = n - 1 in
  for g = 1 to t.ng - 1 do
    let i = ref (group_hash t g land mask) in
    while t.h.(!i) >= 0 do
      i := (!i + 1) land mask
    done;
    t.h.(!i) <- g
  done

let[@zero_alloc] new_group t parent l r =
  if t.ng >= Array.length t.g_parent then grow_groups t;
  let g = t.ng in
  t.ng <- g + 1;
  Array.unsafe_set t.g_parent g parent;
  Array.unsafe_set t.g_level g l;
  (match (Array.unsafe_get t.cols (Array.unsafe_get t.lcols (l - 1))).field with
  | Num f ->
      Float.Array.unsafe_set t.g_num g (numf t f r);
      Array.unsafe_set t.g_str g ""
  | Str f ->
      Float.Array.unsafe_set t.g_num g Float.nan;
      Array.unsafe_set t.g_str g (strf t f r));
  Array.unsafe_set t.g_members g 0;
  Array.unsafe_set t.g_coll g 0;
  Array.unsafe_set t.g_ver g (tick t);
  reset_group t g;
  g

(* The child of [parent] at level [l] holding row [r]'s key, made if new. *)
let[@zero_alloc] child t parent l r =
  let mask = Array.length t.h - 1 in
  let i = ref (key_hash t parent l r land mask) and res = ref (-1) in
  while !res < 0 do
    let g = Array.unsafe_get t.h !i in
    if g < 0 then begin
      let g = new_group t parent l r in
      Array.unsafe_set t.h !i g;
      res := g
    end
    else if Array.unsafe_get t.g_parent g = parent && key_eq t g l r then res := g
    else i := (!i + 1) land mask
  done;
  if 2 * t.ng > Array.length t.h then rehash t;
  !res

let[@zero_alloc] hidden_by t g =
  let g = ref g and h = ref false in
  while (not !h) && !g > 0 do
    if Array.unsafe_get t.g_coll !g = 1 then h := true;
    g := Array.unsafe_get t.g_parent !g
  done;
  !h

let[@zero_alloc] row_vis t r = Array.unsafe_get t.pass r = 1 && not (hidden_by t (Array.unsafe_get t.leaf r))

let[@zero_alloc] head_vis t g =
  Array.unsafe_get t.g_count g > 0 && not (hidden_by t (Array.unsafe_get t.g_parent g))

let[@zero_alloc] entry_vis t e = if e >= 0 then row_vis t e else head_vis t (-1 - e)

(* ---- Placement ---- *)

let[@inline always] following_top t =
  if t.newest then 0
  else Int.max 0 ((if t.win then Source.length t.src else Blocks.visible t.b) - t.height_)

(* Show or hide a present entry, keeping the rows on screen put. *)
let[@zero_alloc] show t e v =
  if Blocks.mem t.b e then begin
    let was = Blocks.is_visible t.b e in
    if was <> v then begin
      if was && (not t.follow_) && Blocks.position t.b e < t.top_ then t.top_ <- t.top_ - 1;
      Blocks.set_visible t.b e v;
      if v && (not t.follow_) && t.top_ > 0 && Blocks.position t.b e <= t.top_ then
        t.top_ <- t.top_ + 1;
      t.layout <- t.layout + 1
    end
  end

(* Insert an entry (absent) at its place, invisible. *)
let[@zero_alloc] insert t e =
  let b = t.b in
  let nb = Blocks.nblocks b in
  let lo = ref 0 and hi = ref nb in
  while !lo < !hi do
    let mid = (!lo + !hi) / 2 in
    if cmp t (Blocks.get b mid (Blocks.block_count b mid - 1)) e > 0 then hi := mid else lo := mid + 1
  done;
  if nb = 0 then Blocks.insert b 0 0 e false
  else if !lo = nb then Blocks.insert b (nb - 1) (Blocks.block_count b (nb - 1)) e false
  else begin
    let k = !lo in
    let lo = ref 0 and hi = ref (Blocks.block_count b k - 1) in
    while !lo < !hi do
      let mid = (!lo + !hi) / 2 in
      if cmp t (Blocks.get b k mid) e > 0 then hi := mid else lo := mid + 1
    done;
    Blocks.insert b k !lo e false
  end;
  t.layout <- t.layout + 1

let[@zero_alloc] delete t e =
  show t e false;
  Blocks.remove t.b e;
  t.layout <- t.layout + 1

(* Cache row [r]'s contributions. *)
let[@zero_alloc] take_values t r =
  let o = r * t.ns in
  for s = 0 to t.ns - 1 do
    let f = Array.unsafe_get t.slot_f s and w = Array.unsafe_get t.slot_w s in
    Float.Array.unsafe_set t.cv (o + s) (if f >= 0 then numf t f r else Float.nan);
    Float.Array.unsafe_set t.cw (o + s) (if w >= 0 then numf t w r else Float.nan)
  done

(* Add passing row [r] to group [g] and its ancestors; [blocks]: update
   header visibility (false while bulk-building). *)
let[@zero_alloc] contribute t r g blocks =
  take_values t r;
  let o = r * t.ns in
  let g = ref g in
  while !g >= 0 do
    let x = !g in
    let c = Array.unsafe_get t.g_count x in
    Array.unsafe_set t.g_count x (c + 1);
    if Array.unsafe_get t.g_last x < r then Array.unsafe_set t.g_last x r;
    let a = x * t.ns in
    for s = 0 to t.ns - 1 do
      let v = Float.Array.unsafe_get t.cv (o + s) in
      if not (is_nan v) then begin
        let i = a + s in
        Float.Array.unsafe_set t.a_sum i (Float.Array.unsafe_get t.a_sum i +. v);
        Float.Array.unsafe_set t.a_n i (Float.Array.unsafe_get t.a_n i +. 1.);
        if v < Float.Array.unsafe_get t.a_min i then Float.Array.unsafe_set t.a_min i v;
        if v > Float.Array.unsafe_get t.a_max i then Float.Array.unsafe_set t.a_max i v;
        let w = Float.Array.unsafe_get t.cw (o + s) in
        if not (is_nan w) then begin
          Float.Array.unsafe_set t.a_w i (Float.Array.unsafe_get t.a_w i +. w);
          Float.Array.unsafe_set t.a_wv i (Float.Array.unsafe_get t.a_wv i +. (w *. v))
        end
      end
    done;
    Array.unsafe_set t.g_ver x (tick t);
    if blocks && c = 0 && x > 0 then show t (-1 - x) (head_vis t x);
    g := Array.unsafe_get t.g_parent x
  done

let[@zero_alloc] withdraw t r g =
  let o = r * t.ns in
  let g = ref g in
  while !g >= 0 do
    let x = !g in
    let c = Array.unsafe_get t.g_count x - 1 in
    if c = 0 then reset_group t x
    else begin
      Array.unsafe_set t.g_count x c;
      if Array.unsafe_get t.g_last x = r then Array.unsafe_set t.g_dirty x 1;
      let a = x * t.ns in
      for s = 0 to t.ns - 1 do
        let v = Float.Array.unsafe_get t.cv (o + s) in
        if not (is_nan v) then begin
          let i = a + s in
          Float.Array.unsafe_set t.a_sum i (Float.Array.unsafe_get t.a_sum i -. v);
          Float.Array.unsafe_set t.a_n i (Float.Array.unsafe_get t.a_n i -. 1.);
          if v <= Float.Array.unsafe_get t.a_min i || v >= Float.Array.unsafe_get t.a_max i then
            Array.unsafe_set t.g_dirty x 1;
          let w = Float.Array.unsafe_get t.cw (o + s) in
          if not (is_nan w) then begin
            Float.Array.unsafe_set t.a_w i (Float.Array.unsafe_get t.a_w i -. w);
            Float.Array.unsafe_set t.a_wv i (Float.Array.unsafe_get t.a_wv i -. (w *. v))
          end
        end
      done
    end;
    Array.unsafe_set t.g_ver x (tick t);
    if c = 0 && x > 0 then show t (-1 - x) false;
    g := Array.unsafe_get t.g_parent x
  done

let[@zero_alloc] place t r =
  let g = ref 0 in
  for l = 1 to t.nlev do
    let c = child t !g l r in
    let m = Array.unsafe_get t.g_members c in
    Array.unsafe_set t.g_members c (m + 1);
    if m = 0 then insert t (-1 - c);
    g := c
  done;
  Array.unsafe_set t.leaf r !g;
  let p = passes t r in
  Array.unsafe_set t.pass r (if p then 1 else 0);
  if p then contribute t r !g true;
  insert t r;
  if p then show t r (row_vis t r);
  Array.unsafe_set t.rver r (tick t)

let[@zero_alloc] unplace t r =
  let g = Array.unsafe_get t.leaf r in
  if Array.unsafe_get t.pass r = 1 then withdraw t r g;
  delete t r;
  let g = ref g in
  while !g > 0 do
    let x = !g in
    let m = Array.unsafe_get t.g_members x - 1 in
    Array.unsafe_set t.g_members x m;
    if m = 0 then delete t (-1 - x);
    g := Array.unsafe_get t.g_parent x
  done

let[@zero_alloc assume] [@inline never] grow_rows t n =
  let n = Int.max n (Array.length t.pass * 3 / 2) in
  t.pass <- regrow_i t.pass n 0;
  t.leaf <- regrow_i t.leaf n 0;
  t.rver <- regrow_i t.rver n 0;
  t.cv <- regrow_f t.cv (n * t.ns);
  t.cw <- regrow_f t.cw (n * t.ns);
  Blocks.ensure t.b ~rows:n ~groups:0

let[@zero_alloc] appended t =
  let n = Source.length t.src in
  if t.win then begin
    if n > t.known then t.layout <- t.layout + 1;
    t.known <- n
  end
  else begin
    if n > Array.length t.pass then grow_rows t n;
    while t.known < n do
      let r = t.known in
      t.known <- r + 1;
      place t r
    done
  end

let[@zero_alloc] changed t r =
  if t.win then t.layout <- t.layout + 1
  else if r >= 0 && r < t.known then begin
    unplace t r;
    place t r
  end

(* ---- Flash ---- *)

let[@zero_alloc] record t row col dir (now : float#) =
  let n = Array.unsafe_get t.fl_n col in
  let ct = Array.unsafe_get t.fl_t col and cd = Array.unsafe_get t.fl_d col in
  if row >= n then begin
    Column.reserve ct (row + 1);
    Column.reserve cd (row + 1);
    for i = n to row do
      Column.set ct i Float.neg_infinity;
      Column.set cd i 0.
    done;
    Array.unsafe_set t.fl_n col (row + 1)
  end;
  Column.set ct row (Float_u.to_float now);
  Column.set cd row (Float.of_int dir)

let[@zero_alloc] note_change t ~row ~col ~dir ~now =
  record t row col (if dir < 0 then -1 else if dir > 0 then 1 else 0) now;
  if (not t.win) && row < t.known then Array.unsafe_set t.rver row (tick t)

let[@zero_alloc] set_num t ~row ~col v ~now =
  match (Array.unsafe_get t.cols col).field with
  | Str _ -> invalid_arg "Datatable.set_num: a text column"
  | Num f ->
      let old = numf t f row and x = Float_u.to_float v in
      Source.set_num t.src ~row ~field:f x;
      if not (feq old x) then record t row col (if x > old then 1 else if x < old then -1 else 0) now;
      if (not t.win) && row < t.known then
        if Array.unsafe_get t.num_used f then changed t row else Array.unsafe_set t.rver row (tick t)

let[@zero_alloc] set_text t ~row ~col v ~now =
  match (Array.unsafe_get t.cols col).field with
  | Num _ -> invalid_arg "Datatable.set_text: a numeric column"
  | Str f ->
      let old = strf t f row in
      Source.set_text t.src ~row ~field:f v;
      if not (seq old v) then record t row col 0 now;
      if (not t.win) && row < t.known then
        if Array.unsafe_get t.str_used f then changed t row else Array.unsafe_set t.rver row (tick t)

let changed_at t ~row ~col = if row < t.fl_n.(col) then Column.get t.fl_t.(col) row else Float.neg_infinity
let change_dir t ~row ~col = if row < t.fl_n.(col) then Float.to_int (Column.get t.fl_d.(col) row) else 0

(* ---- Rebuilding (slow paths) ---- *)

let uses t =
  Array.fill t.num_used 0 (Array.length t.num_used) false;
  Array.fill t.str_used 0 (Array.length t.str_used) false;
  let use c =
    match t.cols.(c).field with Num f -> t.num_used.(f) <- true | Str f -> t.str_used.(f) <- true
  in
  Array.iter use t.active;
  Array.iter use t.skeys;
  Array.iter use t.lcols;
  Array.iteri (fun c a -> match a with None -> () | Some (Wmean w) -> use c; use w | Some _ -> use c) t.aggs;
  if Array.length t.tokens > 0 then Array.iter use t.text_cols

let slots t =
  let cs = ref [] in
  Array.iteri (fun c a -> if Option.is_some a then cs := c :: !cs) t.aggs;
  let cs = Array.of_list (List.rev !cs) in
  t.ns <- Array.length cs;
  Array.fill t.col_slot 0 (Array.length t.col_slot) (-1);
  Array.iteri (fun s c -> t.col_slot.(c) <- s) cs;
  t.slot_f <- Array.map (fun c -> match t.cols.(c).field with Num f -> f | Str _ -> -1) cs;
  t.slot_w <-
    Array.map
      (fun c -> match t.aggs.(c) with Some (Wmean w) -> (match t.cols.(w).field with Num f -> f | Str _ -> -1) | _ -> -1)
      cs;
  let m = Array.length t.g_parent * Int.max 1 t.ns in
  t.a_sum <- Float.Array.make m 0.;
  t.a_n <- Float.Array.make m 0.;
  t.a_w <- Float.Array.make m 0.;
  t.a_wv <- Float.Array.make m 0.;
  t.a_min <- Float.Array.make m 0.;
  t.a_max <- Float.Array.make m 0.;
  let n = Array.length t.pass * Int.max 1 t.ns in
  t.cv <- Float.Array.make n 0.;
  t.cw <- Float.Array.make n 0.

(* Directions of the grouping levels: from the sort if it has the column. *)
let level_dirs t =
  t.ldirs <-
    Array.map
      (fun c ->
        let d = ref 0 in
        Array.iteri (fun k sc -> if sc = c && !d = 0 then d := t.sdirs.(k)) t.skeys;
        if !d = 0 then 1 else !d)
      t.lcols

(* Recompute pass flags, counts and aggregates, then visibility. O(n). *)
let refilter t =
  for g = 0 to t.ng - 1 do
    reset_group t g;
    t.g_ver.(g) <- tick t
  done;
  for r = 0 to t.known - 1 do
    let p = passes t r in
    t.pass.(r) <- (if p then 1 else 0);
    if p then contribute t r t.leaf.(r) false
  done;
  Blocks.recount t.b (entry_vis t);
  t.layout <- t.layout + 1

(* Re-sort the existing entries (groups kept). *)
let resort t =
  let n = Blocks.length t.b in
  let es = Array.make n 0 in
  let j = ref 0 in
  for k = 0 to Blocks.nblocks t.b - 1 do
    for i = 0 to Blocks.block_count t.b k - 1 do
      es.(!j) <- Blocks.get t.b k i;
      incr j
    done
  done;
  Array.stable_sort (cmp t) es;
  Blocks.load t.b es n (entry_vis t);
  t.layout <- t.layout + 1

(* Rebuild groups and placement from the source. *)
let regroup t =
  t.ng <- 1;
  Array.fill t.h 0 (Array.length t.h) (-1);
  t.g_parent.(0) <- -1;
  t.g_level.(0) <- 0;
  t.g_members.(0) <- 0;
  t.g_coll.(0) <- 0;
  Blocks.clear t.b;
  for r = 0 to t.known - 1 do
    let g = ref 0 in
    for l = 1 to t.nlev do
      let c = child t !g l r in
      t.g_members.(c) <- t.g_members.(c) + 1;
      g := c
    done;
    t.leaf.(r) <- !g
  done;
  Blocks.ensure t.b ~rows:t.known ~groups:t.ng;
  let heads = ref 0 in
  for g = 1 to t.ng - 1 do
    if t.g_members.(g) > 0 then incr heads
  done;
  let es = Array.make (t.known + !heads) 0 in
  for r = 0 to t.known - 1 do
    es.(r) <- r
  done;
  let j = ref t.known in
  for g = 1 to t.ng - 1 do
    if t.g_members.(g) > 0 then begin
      es.(!j) <- -1 - g;
      incr j
    end
  done;
  (* Pass flags and aggregates before sorting, so visibility is known. *)
  for g = 0 to t.ng - 1 do
    reset_group t g;
    t.g_ver.(g) <- tick t
  done;
  for r = 0 to t.known - 1 do
    let p = passes t r in
    t.pass.(r) <- (if p then 1 else 0);
    if p then contribute t r t.leaf.(r) false
  done;
  Array.stable_sort (cmp t) es;
  Blocks.load t.b es (Array.length es) (entry_vis t);
  t.layout <- t.layout + 1

(* After a view change on a windowed source: drop the cache, ask again. *)
let requery t =
  Source.invalidate t.src;
  t.layout <- t.layout + 1;
  Source.want t.src ~lo:(t.top_ - t.height_) ~hi:(t.top_ + (2 * t.height_))

let refresh t =
  if t.win then requery t
  else begin
    t.known <- Source.length t.src;
    if t.known > Array.length t.pass then grow_rows t t.known;
    for r = 0 to t.known - 1 do
      t.rver.(r) <- tick t
    done;
    regroup t
  end

(* ---- Creation ---- *)

let check_field src c =
  let bad () = invalid_arg ("Datatable.create: column " ^ c.name) in
  (match c.field with
  | Num f -> if f < 0 || f >= Source.nums src then bad ()
  | Str f -> if f < 0 || f >= Source.texts src then bad ());
  match (c.kind, c.field) with
  | Text, Num _ -> bad ()
  | (Number _ | Price _ | Change _ | Bar _ | Spark), Str _ -> bad ()
  | _ -> ()

let create ?(order = Oldest_first) cols src =
  Array.iter (check_field src) cols;
  let nc = Array.length cols in
  let text_cols =
    Array.of_list (List.filter (fun c -> match cols.(c).field with Str _ -> true | Num _ -> false) (List.init nc Fun.id))
  in
  let t =
    { cols; src; newest = (match order with Newest_first -> true | Oldest_first -> false);
      win = Source.is_windowed src; b = Blocks.create (); known = 0; filters = Array.make nc None;
      needles = Array.make nc ""; active = [||]; tokens = [||]; search_s = ""; text_cols; sort_l = [];
      skeys = [||]; sdirs = [||]; group_l = []; lcols = [||]; ldirs = [||]; nlev = 0; aggs = Array.make nc None;
      ns = 0; slot_f = [||]; slot_w = [||]; col_slot = Array.make nc (-1);
      num_used = Array.make (Source.nums src) false; str_used = Array.make (Source.texts src) false;
      pass = [||]; leaf = [||]; rver = [||]; cv = Float.Array.make 0 0.; cw = Float.Array.make 0 0.; ng = 1;
      g_parent = [||]; g_level = [||]; g_num = Float.Array.make 0 0.; g_str = [||]; g_members = [||];
      g_count = [||]; g_coll = [||]; g_ver = [||]; g_last = [||]; g_dirty = [||]; a_sum = Float.Array.make 0 0.;
      a_n = Float.Array.make 0 0.; a_w = Float.Array.make 0 0.; a_wv = Float.Array.make 0 0.;
      a_min = Float.Array.make 0 0.; a_max = Float.Array.make 0 0.; h = Array.make 64 (-1); clock = 0; layout = 0;
      fl_t = Array.init nc (fun _ -> Column.create ~bits:10 ()); fl_d = Array.init nc (fun _ -> Column.create ~bits:10 ());
      fl_n = Array.make nc 0; corder = Array.init nc Fun.id; widths = Array.map (fun c -> c.width) cols;
      pins = Array.make nc Unpinned; hide = Array.make nc false; disp = Array.init nc Fun.id;
      dpos = Array.init nc Fun.id; top_ = 0; height_ = 0; follow_ = false; cur = none; sel = [||]; nsel = 0 }
  in
  grow_groups t;
  t.g_parent.(0) <- -1;
  reset_group t 0;
  appended t;
  t

(* ---- View state ---- *)

let is_num t c = match t.cols.(c).field with Num _ -> true | Str _ -> false

let set_filter t ~col p =
  (match p with
  | None -> ()
  | Some (Eq _ | Lt _ | Gt _ | Between _ | One_of _) ->
      if not (is_num t col) then invalid_arg "Datatable.set_filter: numeric test on a text column"
  | Some (Is _ | Any_of _ | Contains _) ->
      if is_num t col then invalid_arg "Datatable.set_filter: text test on a numeric column");
  t.filters.(col) <- p;
  t.needles.(col) <- (match p with Some (Contains s) -> String.lowercase_ascii s | _ -> "");
  t.active <-
    Array.of_list (List.filter (fun c -> Option.is_some t.filters.(c)) (List.init (Array.length t.cols) Fun.id));
  uses t;
  if t.win then requery t else refilter t

let filter t c = t.filters.(c)

let set_search t s =
  t.search_s <- s;
  t.tokens <-
    Array.of_list
      (List.filter (fun w -> String.length w > 0) (String.split_on_char ' ' (String.lowercase_ascii s)));
  uses t;
  if t.win then requery t else refilter t

let search t = t.search_s

let int_of_dir = function Asc -> 1 | Desc -> -1

let set_sort t keys =
  let keys = List.filter (fun (c, _) -> c >= 0 && c < Array.length t.cols) keys in
  t.sort_l <- keys;
  t.skeys <- Array.of_list (List.map fst keys);
  t.sdirs <- Array.of_list (List.map (fun (_, d) -> int_of_dir d) keys);
  level_dirs t;
  uses t;
  if t.win then requery t else resort t

let sort t = t.sort_l

let set_group t cols =
  let cols = List.filter (fun c -> c >= 0 && c < Array.length t.cols) cols in
  t.group_l <- cols;
  t.lcols <- Array.of_list cols;
  t.nlev <- Array.length t.lcols;
  level_dirs t;
  uses t;
  if t.win then requery t else regroup t

let groups t = t.group_l

let set_agg t ~col a =
  (match a with
  | None | Some (Count | Last) -> ()
  | Some (Sum | Mean | Min | Max) -> if not (is_num t col) then invalid_arg "Datatable.set_agg: text column"
  | Some (Wmean w) ->
      if not (is_num t col && w >= 0 && w < Array.length t.cols && is_num t w) then
        invalid_arg "Datatable.set_agg: weighted mean needs numeric columns");
  t.aggs.(col) <- a;
  slots t;
  uses t;
  if not t.win then refilter t

let agg t c = t.aggs.(c)

(* ---- Reading ---- *)

let[@zero_alloc] rows t = if t.win then Source.length t.src else Blocks.visible t.b
let[@zero_alloc] row t i = if t.win then i else Blocks.nth t.b i

let[@zero_alloc] find t e =
  if t.win then if e >= 0 && e < Source.length t.src then e else -1
  else if Blocks.is_visible t.b e then Blocks.position t.b e
  else -1

let[@zero_alloc] version t i =
  if t.win then Source.stamp t.src i
  else
    let e = Blocks.nth t.b i in
    if e >= 0 then Array.unsafe_get t.rver e else Array.unsafe_get t.g_ver (-1 - e)

let layout_version t = t.layout

(* ---- Groups ---- *)

let group_level t g = t.g_level.(g)
let group_parent t g = t.g_parent.(g)
let group_count t g = t.g_count.(g)
let group_key_num t g = if g > 0 then Float.Array.get t.g_num g else Float.nan

(* Visit the passing rows of group [g]'s subtree. *)
let iter_rows t g f =
  if g = 0 then
    for r = 0 to t.known - 1 do
      if t.pass.(r) = 1 then f r
    done
  else if Blocks.mem t.b (-1 - g) then begin
    let lvl = t.g_level.(g) in
    let at = Blocks.locate t.b (-1 - g) in
    let k = ref (at / Blocks.cap) and i = ref ((at mod Blocks.cap) + 1) and go = ref true in
    while !go && !k < Blocks.nblocks t.b do
      if !i >= Blocks.block_count t.b !k then begin
        incr k;
        i := 0
      end
      else begin
        let e = Blocks.get t.b !k !i in
        let inside =
          if e >= 0 then anc t t.leaf.(e) lvl = g
          else
            let h = -1 - e in
            t.g_level.(h) > lvl && anc t h lvl = g
        in
        if not inside then go := false
        else begin
          if e >= 0 && t.pass.(e) = 1 then f e;
          incr i
        end
      end
    done
  end

(* Recompute min, max and last after the extreme row left. *)
let fix t g =
  let a = g * t.ns in
  fill_f t.a_min a t.ns Float.infinity;
  fill_f t.a_max a t.ns Float.neg_infinity;
  t.g_last.(g) <- -1;
  iter_rows t g (fun r ->
      if r > t.g_last.(g) then t.g_last.(g) <- r;
      for s = 0 to t.ns - 1 do
        let v = Float.Array.get t.cv ((r * t.ns) + s) in
        if v < Float.Array.get t.a_min (a + s) then Float.Array.set t.a_min (a + s) v;
        if v > Float.Array.get t.a_max (a + s) then Float.Array.set t.a_max (a + s) v
      done);
  t.g_dirty.(g) <- 0

let agg_value t ~group ~col =
  match t.aggs.(col) with
  | None -> Float.nan
  | Some a -> (
      if t.win then Float.nan
      else begin
        if t.g_dirty.(group) = 1 then fix t group;
        let i = (group * t.ns) + t.col_slot.(col) in
        let n = Float.Array.get t.a_n i in
        match a with
        | Count -> Float.of_int t.g_count.(group)
        | Sum -> Float.Array.get t.a_sum i
        | Mean -> if n > 0. then Float.Array.get t.a_sum i /. n else Float.nan
        | Wmean _ ->
            let w = Float.Array.get t.a_w i in
            if w <> 0. then Float.Array.get t.a_wv i /. w else Float.nan
        | Min -> if n > 0. then Float.Array.get t.a_min i else Float.nan
        | Max -> if n > 0. then Float.Array.get t.a_max i else Float.nan
        | Last -> (
            let r = t.g_last.(group) in
            match t.cols.(col).field with Num f when r >= 0 -> numf t f r | _ -> Float.nan)
      end)

let set_collapsed t g v =
  if g > 0 && g < t.ng && (t.g_coll.(g) = 1) <> v then begin
    t.g_coll.(g) <- (if v then 1 else 0);
    t.g_ver.(g) <- tick t;
    if Blocks.mem t.b (-1 - g) then begin
      (* Re-mark the subtree. *)
      let lvl = t.g_level.(g) in
      let at = Blocks.locate t.b (-1 - g) in
      let k = ref (at / Blocks.cap) and i = ref ((at mod Blocks.cap) + 1) and go = ref true in
      while !go && !k < Blocks.nblocks t.b do
        if !i >= Blocks.block_count t.b !k then begin
          incr k;
          i := 0
        end
        else begin
          let e = Blocks.get t.b !k !i in
          let inside =
            if e >= 0 then anc t t.leaf.(e) lvl = g
            else
              let h = -1 - e in
              t.g_level.(h) > lvl && anc t h lvl = g
          in
          if not inside then go := false
          else begin
            show t e (entry_vis t e);
            (* [show] never moves entries, so the index stays valid. *)
            incr i
          end
        end
      done
    end
  end

let collapsed t g = g > 0 && g < t.ng && t.g_coll.(g) = 1

let collapse_all t v =
  for g = 1 to t.ng - 1 do
    t.g_coll.(g) <- (if v then 1 else 0);
    t.g_ver.(g) <- tick t
  done;
  if not t.win then begin
    Blocks.recount t.b (entry_vis t);
    t.layout <- t.layout + 1
  end

(* ---- Columns ---- *)

let redisplay t =
  let code = function Left -> 0 | Unpinned -> 1 | Right -> 2 in
  let pick p = List.filter (fun c -> (not t.hide.(c)) && code t.pins.(c) = code p) (Array.to_list t.corder) in
  let d = Array.of_list (pick Left @ pick Unpinned @ pick Right) in
  t.disp <- d;
  Array.fill t.dpos 0 (Array.length t.dpos) (-1);
  Array.iteri (fun i c -> t.dpos.(c) <- i) d

let display t = Array.copy t.disp
let column_order t = Array.copy t.corder

let move_column t ~col ~to_ =
  let rest = List.filter (fun c -> c <> col) (Array.to_list t.corder) in
  let to_ = Int.max 0 (Int.min to_ (List.length rest)) in
  let l = List.filteri (fun i _ -> i < to_) rest @ (col :: List.filteri (fun i _ -> i >= to_) rest) in
  List.iteri (fun i c -> t.corder.(i) <- c) l;
  redisplay t

let set_width t ~col w = t.widths.(col) <- Int.max 0 w
let width t c = t.widths.(c)

let set_pin t ~col p =
  t.pins.(col) <- p;
  redisplay t

let pin t c = t.pins.(c)

let set_hidden t ~col h =
  t.hide.(col) <- h;
  redisplay t

let hidden t c = t.hide.(c)

(* ---- Viewport ---- *)

let height t = t.height_
let follow t = t.follow_

let top t =
  let n = rows t in
  if t.follow_ then following_top t else Int.max 0 (Int.min t.top_ (n - 1))

let set_viewport t ~top ~height =
  t.top_ <- Int.max 0 top;
  t.height_ <- Int.max 0 height;
  t.follow_ <- false;
  if t.win then Source.want t.src ~lo:(t.top_ - t.height_) ~hi:(t.top_ + (2 * t.height_))

let set_follow t v =
  t.top_ <- following_top t;
  t.follow_ <- v;
  if t.win then begin
    let top = top t in
    Source.want t.src ~lo:(top - t.height_) ~hi:(top + (2 * t.height_))
  end

(* ---- Selection ---- *)

let set_current t i = t.cur <- (if i >= 0 && i < rows t then row t i else none)
let current t = if t.cur = none then -1 else find t t.cur

let add_range t ea eb ca cb =
  if 4 * (t.nsel + 1) > Array.length t.sel then begin
    let s = Array.make (8 * (t.nsel + 1)) 0 in
    Array.blit t.sel 0 s 0 (4 * t.nsel);
    t.sel <- s
  end;
  let o = 4 * t.nsel in
  t.sel.(o) <- ea;
  t.sel.(o + 1) <- eb;
  t.sel.(o + 2) <- ca;
  t.sel.(o + 3) <- cb;
  t.nsel <- t.nsel + 1

let select_rows t a b =
  let n = rows t in
  if a >= 0 && b >= 0 && a < n && b < n then add_range t (row t a) (row t b) (-1) (-1)

let select_cells t ~row_a ~col_a ~row_b ~col_b =
  let n = rows t and nd = Array.length t.disp in
  if row_a >= 0 && row_b >= 0 && row_a < n && row_b < n && col_a >= 0 && col_b >= 0 && col_a < nd && col_b < nd
  then add_range t (row t row_a) (row t row_b) t.disp.(col_a) t.disp.(col_b)

let clear_selection t = t.nsel <- 0

(* A range as (row lo, row hi, display column lo, hi), or None when an end
   is hidden. *)
let span t k =
  let o = 4 * k in
  let pa = find t t.sel.(o) and pb = find t t.sel.(o + 1) in
  if pa < 0 || pb < 0 then None
  else if t.sel.(o + 2) < 0 then Some (Int.min pa pb, Int.max pa pb, 0, Array.length t.disp - 1)
  else
    let ca = t.dpos.(t.sel.(o + 2)) and cb = t.dpos.(t.sel.(o + 3)) in
    if ca < 0 || cb < 0 then None else Some (Int.min pa pb, Int.max pa pb, Int.min ca cb, Int.max ca cb)

let selected t ~row ~col =
  let hit = ref false in
  for k = 0 to t.nsel - 1 do
    match span t k with
    | Some (a, b, c0, c1) -> if row >= a && row <= b && col >= c0 && col <= c1 then hit := true
    | None -> ()
  done;
  !hit

(* ---- Text ---- *)

let pow10 = [| 1.; 10.; 100.; 1e3; 1e4; 1e5; 1e6; 1e7; 1e8; 1e9 |]

let tick_decimals tick =
  let d = ref 0 in
  while
    !d < 9
    &&
    let x = tick *. pow10.(!d) in
    Float.abs (x -. Float.round x) > 1e-9 *. Float.max 1. (Float.abs x)
  do
    incr d
  done;
  !d

(* Hex float literal, exact: 0x<mantissa>p<exp>. *)
let hex_float v =
  let m, e = Float.frexp (Float.abs v) in
  let m = ref (Float.ldexp m 53) and e = e - 53 in
  let digits = Buffer.create 16 in
  let hex = "0123456789abcdef" in
  let ds = ref [] in
  while !m > 0. do
    let d = Float.rem !m 16. in
    ds := hex.[Float.to_int d] :: !ds;
    m := (!m -. d) /. 16.
  done;
  List.iter (Buffer.add_char digits) !ds;
  (if v < 0. then "-0x" else "0x") ^ Buffer.contents digits ^ "p" ^ string_of_int e

(* The shortest fixed-point text that reads back exactly, else hex. *)
let exact v =
  if is_nan v then "nan"
  else if v = Float.infinity then "inf"
  else if v = Float.neg_infinity then "-inf"
  else begin
    let r = ref "" and d = ref 0 in
    while String.length !r = 0 && !d <= 9 do
      let s = Scale.Text.fixed !d v in
      (match float_of_string_opt s with Some x when x = v -> r := s | _ -> ());
      incr d
    done;
    if String.length !r > 0 then !r else hex_float v
  end

let fmt_num ~plain kind v =
  if is_nan v then ""
  else
    let fixed d = if plain then Scale.Text.fixed d v else Scale.Text.number ~decimals:d v in
    match kind with
    | Number { decimals } -> fixed decimals
    | Price { tick } ->
        let d = tick_decimals tick in
        let v = if tick > 0. then Float.round (v /. tick) *. tick else v in
        if plain then Scale.Text.fixed d v else Scale.Text.number ~decimals:d v
    | Change { decimals } ->
        let s = fixed decimals in
        if v > 0. && not (String.length s > 0 && s.[0] = '-') then "+" ^ s else s
    | Bar { decimals } -> Scale.Text.fixed decimals v
    | Text | Spark | Custom _ -> exact v

let group_key t g =
  if g <= 0 || g >= t.ng then ""
  else
    let c = t.cols.(t.lcols.(t.g_level.(g) - 1)) in
    match c.field with Str _ -> t.g_str.(g) | Num _ -> fmt_num ~plain:false c.kind (Float.Array.get t.g_num g)

let cell_text ?(plain = false) t e c =
  let col = t.cols.(c) in
  if e >= 0 then
    match col.field with Str f -> strf t f e | Num f -> fmt_num ~plain col.kind (numf t f e)
  else begin
    let g = -1 - e in
    let lvl = if g > 0 then t.g_level.(g) else 0 in
    if lvl > 0 && t.lcols.(lvl - 1) = c then group_key t g
    else
      match (t.aggs.(c), col.field) with
      | None, _ -> ""
      | Some Count, _ -> Scale.Text.fixed 0 (agg_value t ~group:g ~col:c)
      | Some Last, Str f ->
          ignore (agg_value t ~group:g ~col:c);
          let r = t.g_last.(g) in
          if r >= 0 then strf t f r else ""
      | Some _, _ -> fmt_num ~plain col.kind (agg_value t ~group:g ~col:c)
  end

(* ---- Export ---- *)

let csv_field b s =
  let quote = ref false in
  String.iter (fun c -> if c = ',' || c = '"' || c = '\n' || c = '\r' then quote := true) s;
  if !quote then begin
    Buffer.add_char b '"';
    String.iter (fun c -> if c = '"' then Buffer.add_string b "\"\"" else Buffer.add_char b c) s;
    Buffer.add_char b '"'
  end
  else Buffer.add_string b s

let tsv_field b s = String.iter (fun c -> Buffer.add_char b (if c = '\t' || c = '\n' || c = '\r' then ' ' else c)) s

let export ?(selection = false) t fmt =
  let b = Buffer.create 4096 in
  let field = match fmt with Csv -> csv_field b | Tsv -> tsv_field b in
  let sep = match fmt with Csv -> ',' | Tsv -> '\t' in
  let n = rows t and nd = Array.length t.disp in
  let row_in = Array.make n (not selection) and col_in = Array.make nd (not selection) in
  if selection then
    for k = 0 to t.nsel - 1 do
      match span t k with
      | Some (a, z, c0, c1) ->
          for i = a to z do
            row_in.(i) <- true
          done;
          for j = c0 to c1 do
            col_in.(j) <- true
          done
      | None -> ()
    done;
  let line cell =
    let first = ref true in
    for j = 0 to nd - 1 do
      if col_in.(j) then begin
        if not !first then Buffer.add_char b sep;
        first := false;
        field (cell t.disp.(j))
      end
    done;
    Buffer.add_char b '\n'
  in
  line (fun c -> t.cols.(c).name);
  for i = 0 to n - 1 do
    if row_in.(i) then begin
      let e = row t i in
      line (fun c -> cell_text ~plain:true t e c)
    end
  done;
  if (not selection) && Array.exists Option.is_some t.aggs && not t.win then begin
    let first = ref true in
    line (fun c ->
        let s = if !first then "Total" else "" in
        first := false;
        match t.aggs.(c) with None -> s | Some _ -> cell_text ~plain:true t (-1) c)
  end;
  Buffer.contents b

(* ---- Saved views ---- *)

let escape s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | '\\' -> Buffer.add_string b "\\\\"
      | '\t' -> Buffer.add_string b "\\t"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let unescape s =
  let b = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    (if s.[!i] = '\\' && !i + 1 < String.length s then begin
       incr i;
       Buffer.add_char b (match s.[!i] with 't' -> '\t' | 'n' -> '\n' | 'r' -> '\r' | c -> c)
     end
     else Buffer.add_char b s.[!i]);
    incr i
  done;
  Buffer.contents b

let save t =
  let b = Buffer.create 256 in
  let line fs =
    Buffer.add_string b (String.concat "\t" (List.map escape fs));
    Buffer.add_char b '\n'
  in
  let name c = t.cols.(c).name in
  line [ "view"; "1" ];
  Array.iter
    (fun c ->
      line
        [ "column"; name c; string_of_int t.widths.(c);
          (match t.pins.(c) with Unpinned -> "-" | Left -> "left" | Right -> "right");
          (if t.hide.(c) then "hidden" else "shown") ])
    t.corder;
  List.iter (fun (c, d) -> line [ "sort"; name c; (match d with Asc -> "asc" | Desc -> "desc") ]) t.sort_l;
  List.iter (fun c -> line [ "group"; name c ]) t.group_l;
  Array.iteri
    (fun c a ->
      match a with
      | None -> ()
      | Some a ->
          line
            ("agg" :: name c
            ::
            (match a with
            | Sum -> [ "sum" ]
            | Mean -> [ "mean" ]
            | Wmean w -> [ "wmean"; name w ]
            | Min -> [ "min" ]
            | Max -> [ "max" ]
            | Count -> [ "count" ]
            | Last -> [ "last" ])))
    t.aggs;
  Array.iteri
    (fun c p ->
      match p with
      | None -> ()
      | Some p ->
          let nums a = List.map exact (Array.to_list a) in
          line
            ("filter" :: name c
            ::
            (match p with
            | Eq x -> [ "eq"; exact x ]
            | Lt x -> [ "lt"; exact x ]
            | Gt x -> [ "gt"; exact x ]
            | Between (x, y) -> [ "between"; exact x; exact y ]
            | One_of a -> "oneof" :: nums a
            | Is s -> [ "is"; s ]
            | Any_of a -> "anyof" :: Array.to_list a
            | Contains s -> [ "contains"; s ])))
    t.filters;
  Buffer.contents b

let restore t s =
  let col n =
    let r = ref None in
    for c = Array.length t.cols - 1 downto 0 do
      if String.equal t.cols.(c).name n then r := Some c
    done;
    !r
  in
  let mem c l = List.exists (Int.equal c) l in
  let order = ref [] and sorts = ref [] and groups = ref [] in
  let aggs = Array.make (Array.length t.cols) None and filters = Array.make (Array.length t.cols) None in
  let num s = float_of_string_opt s in
  let nums l =
    let xs = List.map num l in
    if List.for_all Option.is_some xs then Some (Array.of_list (List.map Option.get xs)) else None
  in
  List.iter
    (fun ln ->
      match List.map unescape (String.split_on_char '\t' ln) with
      | "column" :: n :: rest -> (
          match col n with
          | None -> ()
          | Some c -> (
              if not (mem c !order) then order := c :: !order;
              match rest with
              | w :: p :: h :: _ ->
                  (match int_of_string_opt w with Some w -> t.widths.(c) <- Int.max 0 w | None -> ());
                  t.pins.(c) <- (match p with "left" -> Left | "right" -> Right | _ -> Unpinned);
                  t.hide.(c) <- String.equal h "hidden"
              | _ -> ()))
      | "sort" :: n :: d :: _ -> (
          match (col n, d) with
          | Some c, "asc" -> sorts := (c, Asc) :: !sorts
          | Some c, "desc" -> sorts := (c, Desc) :: !sorts
          | _ -> ())
      | "group" :: n :: _ -> ( match col n with Some c -> groups := c :: !groups | None -> ())
      | "agg" :: n :: a :: rest -> (
          match col n with
          | None -> ()
          | Some c ->
              let numeric = is_num t c in
              aggs.(c) <-
                (match (a, rest) with
                | "count", _ -> Some Count
                | "last", _ -> Some Last
                | "sum", _ when numeric -> Some Sum
                | "mean", _ when numeric -> Some Mean
                | "min", _ when numeric -> Some Min
                | "max", _ when numeric -> Some Max
                | "wmean", w :: _ when numeric -> (
                    match col w with Some w when is_num t w -> Some (Wmean w) | _ -> None)
                | _ -> None))
      | "filter" :: n :: p :: args -> (
          match col n with
          | None -> ()
          | Some c ->
              let numeric = is_num t c in
              filters.(c) <-
                (match (p, args) with
                | "eq", [ x ] when numeric -> Option.map (fun x -> Eq x) (num x)
                | "lt", [ x ] when numeric -> Option.map (fun x -> Lt x) (num x)
                | "gt", [ x ] when numeric -> Option.map (fun x -> Gt x) (num x)
                | "between", [ x; y ] when numeric -> (
                    match (num x, num y) with Some x, Some y -> Some (Between (x, y)) | _ -> None)
                | "oneof", l when numeric -> Option.map (fun a -> One_of a) (nums l)
                | "is", [ x ] when not numeric -> Some (Is x)
                | "anyof", l when not numeric -> Some (Any_of (Array.of_list l))
                | "contains", [ x ] when not numeric -> Some (Contains x)
                | _ -> None))
      | _ -> ())
    (String.split_on_char '\n' s);
  (* Named columns first, in the view's order, then the rest as they were. *)
  let named = List.rev !order in
  let rest = List.filter (fun c -> not (mem c named)) (Array.to_list t.corder) in
  List.iteri (fun i c -> t.corder.(i) <- c) (named @ rest);
  redisplay t;
  Array.blit filters 0 t.filters 0 (Array.length filters);
  Array.iteri (fun c p -> t.needles.(c) <- (match p with Some (Contains s) -> String.lowercase_ascii s | _ -> "")) filters;
  t.active <- Array.of_list (List.filter (fun c -> Option.is_some filters.(c)) (List.init (Array.length t.cols) Fun.id));
  Array.blit aggs 0 t.aggs 0 (Array.length aggs);
  slots t;
  let sorts = List.rev !sorts in
  t.sort_l <- sorts;
  t.skeys <- Array.of_list (List.map fst sorts);
  t.sdirs <- Array.of_list (List.map (fun (_, d) -> int_of_dir d) sorts);
  let groups = List.rev !groups in
  t.group_l <- groups;
  t.lcols <- Array.of_list groups;
  t.nlev <- Array.length t.lcols;
  level_dirs t;
  uses t;
  if t.win then requery t else regroup t
