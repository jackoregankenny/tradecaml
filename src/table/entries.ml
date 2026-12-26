(* Block ids index [items] (block b holds [items.(b*cap) ..], [cnt.(b)] of
   them) and [vis] (its visible count). [order] lists the live blocks in
   sequence and [bidx] inverts it; [fen] is a 1-based Fenwick tree over
   [vis] in order. [rw]/[gw] give a row's / header's block (-1 absent) and
   [rv]/[gv] its visibility (0/1). Live ids are reserved before insertion.
   A nonnegative location means the entry occurs exactly once in that
   block, so index_in stops within cnt. Fenwick descent starts only at a
   rank below total and ends at a rank below the selected block's vis.
   Block storage is checked before multiplying, so packed positions fit. *)

type t = {
  cap : int;
  mutable items : int array;
  mutable cnt : int array;
  mutable vis : int array;
  mutable order : int array;
  mutable bidx : int array;
  mutable fen : int array;
  mutable free : int array;
  mutable nb : int;
  mutable nfree : int;
  mutable nids : int;
  mutable len : int;
  mutable total : int;
  mutable rw : int array;
  mutable rv : int array;
  mutable gw : int array;
  mutable gv : int array;
}

let create ~block:cap =
  let initial = Grow.next ~have:0 ~need:1 in
  if cap < 4 || cap > Sys.max_array_length / initial then invalid_arg "Entries.create: invalid block size";
  { cap; items = [||]; cnt = [||]; vis = [||]; order = [||]; bidx = [||]; fen = [| 0 |]; free = [||]; nb = 0;
    nfree = 0; nids = 0; len = 0; total = 0; rw = [||]; rv = [||]; gw = [||]; gv = [||] }

let visible t = t.total
let blocks t = t.nb

(* ---- Growth: the only allocation, by half again, through [Grow] ---- *)

let[@inline always] keep a n fill = Grow.ints_keep a n ~fill
let[@inline always] next a n = Grow.next ~have:(Array.length a) ~need:n

(* Only the short ones: the other may be 100,000 rows, not to be copied. *)
let[@zero_alloc] [@inline never] grow_ids t rows groups =
  if rows > Array.length t.rw then begin
    let n = next t.rw rows in
    t.rw <- keep t.rw n (-1);
    t.rv <- keep t.rv n 0
  end;
  if groups > Array.length t.gw then begin
    let n = next t.gw groups in
    t.gw <- keep t.gw n (-1);
    t.gv <- keep t.gv n 0
  end

let[@zero_alloc] [@inline never] grow_blocks t =
  let n = next t.cnt (t.nids + 1) in
  if n > Sys.max_array_length / t.cap then invalid_arg "Entries: too many blocks";
  t.items <- keep t.items (n * t.cap) 0;
  t.cnt <- keep t.cnt n 0;
  t.vis <- keep t.vis n 0;
  t.order <- keep t.order n 0;
  t.bidx <- keep t.bidx n (-1);
  t.free <- keep t.free n 0;
  t.fen <- keep t.fen (n + 1) 0

let[@zero_alloc] reserve t ~rows ~groups =
  if rows > Array.length t.rw || groups > Array.length t.gw then grow_ids t rows groups

(* ---- Entry attributes ---- *)

let[@inline] where t e = if e >= 0 then Array.unsafe_get t.rw e else Array.unsafe_get t.gw (-1 - e)
let[@inline] set_where t e b = if e >= 0 then Array.unsafe_set t.rw e b else Array.unsafe_set t.gw (-1 - e) b
let[@inline] vis_of t e = if e >= 0 then Array.unsafe_get t.rv e else Array.unsafe_get t.gv (-1 - e)
let[@inline] set_vis_of t e v = if e >= 0 then Array.unsafe_set t.rv e v else Array.unsafe_set t.gv (-1 - e) v

let[@zero_alloc] mem t e =
  if e >= 0 then e < Array.length t.rw && Array.unsafe_get t.rw e >= 0
  else -1 - e < Array.length t.gw && Array.unsafe_get t.gw (-1 - e) >= 0

let[@zero_alloc] is_visible t e = mem t e && vis_of t e = 1
let[@inline] item t b i = Array.unsafe_get t.items ((b * t.cap) + i)
let[@inline] set_item t b i e = Array.unsafe_set t.items ((b * t.cap) + i) e
let[@inline] block t k = Array.unsafe_get t.order k
let block_length t k = Array.unsafe_get t.cnt (block t k)
let get t k i = item t (block t k) i

(* ---- Fenwick tree over the visible counts, by order index ---- *)

let[@zero_alloc] fen_add t k d =
  let k = ref (k + 1) in
  while !k <= t.nb do
    Array.unsafe_set t.fen !k (Array.unsafe_get t.fen !k + d);
    k := !k + (!k land - !k)
  done

(* Visible entries in the blocks before order index [k]. *)
let[@zero_alloc] fen_prefix t k =
  let s = ref 0 and k = ref k in
  while !k > 0 do
    s := !s + Array.unsafe_get t.fen !k;
    k := !k - (!k land - !k)
  done;
  !s

(* O(blocks), after a block is added or dropped: one in [n / cap] inserts
   or removes. *)
let[@zero_alloc] fen_rebuild t =
  for k = 1 to t.nb do
    Array.unsafe_set t.fen k (Array.unsafe_get t.vis (block t (k - 1)))
  done;
  for k = 1 to t.nb do
    let p = k + (k land -k) in
    if p <= t.nb then Array.unsafe_set t.fen p (Array.unsafe_get t.fen p + Array.unsafe_get t.fen k)
  done

(* The order index of the block holding visible position [n], and [n]'s
   rank inside it, as [k * cap + rank] (an int, so nothing is boxed). *)
let[@zero_alloc] fen_find t n =
  let step = ref 1 and k = ref 0 and rem = ref n in
  while !step * 2 <= t.nb do
    step := !step * 2
  done;
  while !step > 0 do
    let j = !k + !step in
    if j <= t.nb && Array.unsafe_get t.fen j <= !rem then (k := j; rem := !rem - Array.unsafe_get t.fen j);
    step := !step / 2
  done;
  (!k * t.cap) + !rem

(* ---- Blocks ---- *)

let[@zero_alloc] new_block t =
  if t.nfree > 0 then (t.nfree <- t.nfree - 1; Array.unsafe_get t.free t.nfree)
  else begin
    if t.nids >= Array.length t.cnt then grow_blocks t;
    t.nids <- t.nids + 1;
    t.nids - 1
  end

(* Put block [b] at order index [k]. *)
let[@zero_alloc] link t k b =
  for j = t.nb - 1 downto k do
    Array.unsafe_set t.order (j + 1) (block t j);
    Array.unsafe_set t.bidx (block t j) (j + 1)
  done;
  Array.unsafe_set t.order k b;
  Array.unsafe_set t.bidx b k;
  t.nb <- t.nb + 1

let[@zero_alloc] unlink t k =
  let b = block t k in
  for j = k + 1 to t.nb - 1 do
    Array.unsafe_set t.order (j - 1) (block t j);
    Array.unsafe_set t.bidx (block t j) (j - 1)
  done;
  t.nb <- t.nb - 1;
  Array.unsafe_set t.free t.nfree b;
  t.nfree <- t.nfree + 1;
  fen_rebuild t

(* An empty block at order index [k]; the caller rebuilds the tree. *)
let[@zero_alloc] open_block t k =
  let b = new_block t in
  Array.unsafe_set t.cnt b 0;
  Array.unsafe_set t.vis b 0;
  link t k b

let[@zero_alloc] opened t k at =
  open_block t k;
  fen_rebuild t;
  at

(* Move the top half of full block [k] into a new block after it. *)
let[@zero_alloc] split t k =
  open_block t (k + 1);
  let b = block t k and b2 = block t (k + 1) and half = t.cap / 2 in
  for i = 0 to t.cap - half - 1 do
    let e = item t b (half + i) in
    set_item t b2 i e;
    set_where t e b2;
    Array.unsafe_set t.vis b2 (Array.unsafe_get t.vis b2 + vis_of t e)
  done;
  Array.unsafe_set t.cnt b half;
  Array.unsafe_set t.cnt b2 (t.cap - half);
  Array.unsafe_set t.vis b (Array.unsafe_get t.vis b - Array.unsafe_get t.vis b2);
  fen_rebuild t

(* Where index [i] of block [k] is once there is room for one more, as
   [k * cap + i]. At either end of a full block a fresh block is opened
   instead of splitting, so append-only use (either way) keeps blocks full. *)
let[@zero_alloc] room t k i =
  let cap = t.cap and half = t.cap / 2 in
  if t.nb = 0 then opened t 0 0
  else if block_length t k < cap then (k * cap) + i
  else if i = 0 then opened t k (k * cap)
  else if i = cap then opened t (k + 1) ((k + 1) * cap)
  else (split t k; if i > half then ((k + 1) * cap) + i - half else (k * cap) + i)

let[@zero_alloc] insert t k i e =
  let at = room t k i in
  let b = block t (at / t.cap) and i = at mod t.cap in
  for j = Array.unsafe_get t.cnt b - 1 downto i do
    set_item t b (j + 1) (item t b j)
  done;
  set_item t b i e;
  Array.unsafe_set t.cnt b (Array.unsafe_get t.cnt b + 1);
  set_where t e b;
  set_vis_of t e 0;
  t.len <- t.len + 1

let[@zero_alloc] index_in t b e =
  let i = ref 0 in
  while item t b !i <> e do
    incr i
  done;
  !i

let[@zero_alloc] set_visible t e v =
  let b = where t e and v = if v then 1 else 0 in
  let d = v - vis_of t e in
  if b >= 0 && d <> 0 then begin
    set_vis_of t e v;
    Array.unsafe_set t.vis b (Array.unsafe_get t.vis b + d);
    fen_add t (Array.unsafe_get t.bidx b) d;
    t.total <- t.total + d
  end

let[@zero_alloc] remove t e =
  let b = where t e in
  if b >= 0 then begin
    set_visible t e false;
    let n = Array.unsafe_get t.cnt b in
    for j = index_in t b e to n - 2 do
      set_item t b j (item t b (j + 1))
    done;
    Array.unsafe_set t.cnt b (n - 1);
    set_where t e (-1);
    t.len <- t.len - 1;
    if n = 1 then unlink t (Array.unsafe_get t.bidx b)
  end

(* ---- Positions ---- *)

let[@zero_alloc] position t e =
  let b = where t e in
  let p = ref (fen_prefix t (Array.unsafe_get t.bidx b)) in
  for i = 0 to index_in t b e - 1 do
    p := !p + vis_of t (item t b i)
  done;
  !p

let[@zero_alloc] nth t n =
  let at = fen_find t n in
  let b = block t (at / t.cap) and rank = ref (at mod t.cap) and i = ref 0 in
  let v = ref (vis_of t (item t b 0)) in
  while !v = 0 || !rank > 0 do
    rank := !rank - !v;
    incr i;
    v := vis_of t (item t b !i)
  done;
  item t b !i

(* The visible entries from position [n] into [buf], in one descent. *)
let[@zero_alloc] fill t n buf =
  let want = Int.max 0 (Int.min (Array.length buf) (t.total - n)) in
  let at = if want > 0 then fen_find t n else 0 in
  let k = ref (at / t.cap) and skip = ref (at mod t.cap) and i = ref 0 and got = ref 0 in
  while !got < want do
    let b = block t !k in
    if !i >= Array.unsafe_get t.cnt b then (incr k; i := 0)
    else begin
      let e = item t b !i in
      if vis_of t e = 1 then if !skip > 0 then decr skip else (Array.unsafe_set buf !got e; incr got);
      incr i
    end
  done;
  want

(* ---- Slow paths ---- *)

let iter_after t e f =
  let b = where t e in
  let k = ref (Array.unsafe_get t.bidx b) and i = ref (index_in t b e + 1) and go = ref true in
  while !go && !k < t.nb do
    if !i >= block_length t !k then (incr k; i := 0)
    else (go := f (get t !k !i); incr i)
  done

let iter t f =
  for k = 0 to t.nb - 1 do
    let b = block t k in
    for i = 0 to t.cnt.(b) - 1 do
      f (item t b i)
    done
  done

let to_array t =
  let a = Array.make t.len 0 and j = ref 0 in
  iter t (fun e -> a.(!j) <- e; incr j);
  a

(* Recompute the blocks' visible counts and the tree from the entries'. *)
let tally t =
  t.total <- 0;
  for k = 0 to t.nb - 1 do
    let b = block t k and v = ref 0 in
    let base = b * t.cap in
    for i = base to base + t.cnt.(b) - 1 do
      v := !v + vis_of t (Array.unsafe_get t.items i)
    done;
    t.vis.(b) <- !v;
    t.total <- t.total + !v
  done;
  fen_rebuild t

let forget t =
  iter t (fun e -> set_where t e (-1));
  t.nb <- 0;
  t.nfree <- 0;
  t.nids <- 0;
  t.len <- 0

(* Append in display order. The caller reserves ids and chooses a fill
   limit in [1,cap], so the last block always has room after opening. *)
let push t limit e =
  if t.nb = 0 || block_length t (t.nb - 1) >= limit then begin
    let b = new_block t in
    t.cnt.(b) <- 0;
    link t t.nb b
  end;
  let b = block t (t.nb - 1) in
  set_item t b t.cnt.(b) e;
  t.cnt.(b) <- t.cnt.(b) + 1;
  set_where t e b;
  t.len <- t.len + 1

(* A fresh table starts in source order (or its reverse) with every row
   visible. Pack full blocks as for incremental appends, build the tree once. *)
let[@zero_alloc] init_rows t ~newest n =
  reserve t ~rows:n ~groups:0;
  for i = 0 to n - 1 do
    let r = if newest then n - 1 - i else i in
    push t t.cap r;
    set_vis_of t r 1
  done;
  tally t

let load t es =
  let most f = Array.fold_left (fun m e -> Int.max m (f e)) 0 es in
  reserve t ~rows:(most (fun e -> e + 1)) ~groups:(most (fun e -> -e));
  forget t;
  (* Leave slack for updates after sorting. *)
  Array.iter (push t (t.cap * 3 / 4)) es;
  tally t

(* Without groups there are no headers or collapsed ancestors. Both
   arrays are indexed by row id, independent of the current sort order. *)
let recount_rows t pass =
  for r = 0 to t.len - 1 do
    t.rv.(r) <- pass.(r)
  done;
  tally t

(* Direct loops, not [iter]: this runs over every row on each filter change. *)
let recount t visible =
  for k = 0 to t.nb - 1 do
    let b = block t k in
    let base = b * t.cap in
    for i = base to base + t.cnt.(b) - 1 do
      let e = Array.unsafe_get t.items i in
      set_vis_of t e (if visible e then 1 else 0)
    done
  done;
  tally t
