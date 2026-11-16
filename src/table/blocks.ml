(* Blocked sequence: see the interface.

   Block ids index [items] (block b holds items [b*cap, b*cap + cnt b)),
   [cnt] and [vis]. [order] lists the live blocks in sequence and [bidx]
   is its inverse. [fen] is a Fenwick tree (1-based) over [vis] in order.
   [rw]/[gw] map a row / group entry to its block id (-1 absent) and
   [rv]/[gv] hold its visibility (0/1). *)

let cap = 64

type t = {
  mutable items : int array;
  mutable cnt : int array;
  mutable vis : int array;
  mutable order : int array;
  mutable bidx : int array;
  mutable nb : int;
  mutable fen : int array;
  mutable free : int array;
  mutable nfree : int;
  mutable nids : int; (* block ids handed out *)
  mutable len : int;
  mutable total : int;
  mutable rw : int array;
  mutable rv : int array;
  mutable gw : int array;
  mutable gv : int array;
}

let create () =
  { items = [||]; cnt = [||]; vis = [||]; order = [||]; bidx = [||]; nb = 0; fen = [| 0 |]; free = [||];
    nfree = 0; nids = 0; len = 0; total = 0; rw = [||]; rv = [||]; gw = [||]; gv = [||] }

let length t = t.len
let visible t = t.total
let nblocks t = t.nb

let[@zero_alloc] fill (a : int array) i n v =
  for k = i to i + n - 1 do
    Array.unsafe_set a k v
  done

let[@zero_alloc] [@inline never] regrow (a : int array) n v =
  let b = Grow.ints n in
  let m = Array.length a in
  Grow.blit_ints a 0 b 0 m;
  fill b m (n - m) v;
  b

let[@zero_alloc assume] [@inline never] ensure_rows t n =
  let n = Int.max n (Array.length t.rw * 3 / 2) in
  t.rw <- regrow t.rw n (-1);
  t.rv <- regrow t.rv n 0

let[@zero_alloc assume] [@inline never] ensure_groups t n =
  let n = Int.max n (Array.length t.gw * 3 / 2) in
  t.gw <- regrow t.gw n (-1);
  t.gv <- regrow t.gv n 0

let ensure t ~rows ~groups =
  if rows > Array.length t.rw then ensure_rows t rows;
  if groups > Array.length t.gw then ensure_groups t groups

let[@inline] where t e = if e >= 0 then Array.unsafe_get t.rw e else Array.unsafe_get t.gw (-1 - e)

let[@inline] set_where t e b =
  if e >= 0 then Array.unsafe_set t.rw e b else Array.unsafe_set t.gw (-1 - e) b

let[@inline] vis_of t e = if e >= 0 then Array.unsafe_get t.rv e else Array.unsafe_get t.gv (-1 - e)
let[@inline] set_vis_of t e v = if e >= 0 then Array.unsafe_set t.rv e v else Array.unsafe_set t.gv (-1 - e) v

let mem t e =
  if e >= 0 then e < Array.length t.rw && Array.unsafe_get t.rw e >= 0
  else -1 - e < Array.length t.gw && Array.unsafe_get t.gw (-1 - e) >= 0

let is_visible t e = mem t e && vis_of t e = 1

(* ---- Fenwick ---- *)

let[@zero_alloc] fen_add t k d =
  let k = ref (k + 1) in
  while !k <= t.nb do
    Array.unsafe_set t.fen !k (Array.unsafe_get t.fen !k + d);
    k := !k + (!k land - !k)
  done

(* Sum of the visible counts of blocks [0, k) in order. *)
let[@zero_alloc] fen_prefix t k =
  let s = ref 0 and k = ref k in
  while !k > 0 do
    s := !s + Array.unsafe_get t.fen !k;
    k := !k - (!k land - !k)
  done;
  !s

let[@zero_alloc assume] [@inline never] grow_fen t n = t.fen <- Grow.ints (Int.max (n + 1) (2 * Array.length t.fen))

let[@zero_alloc] fen_rebuild t =
  if t.nb + 1 > Array.length t.fen then grow_fen t t.nb;
  let f = t.fen in
  Array.unsafe_set f 0 0;
  for k = 1 to t.nb do
    Array.unsafe_set f k (Array.unsafe_get t.vis (Array.unsafe_get t.order (k - 1)))
  done;
  for k = 1 to t.nb do
    let p = k + (k land -k) in
    if p <= t.nb then Array.unsafe_set f p (Array.unsafe_get f p + Array.unsafe_get f k)
  done

(* ---- Blocks ---- *)

let[@zero_alloc assume] [@inline never] grow_blocks t =
  let n = Int.max 16 (2 * Array.length t.cnt) in
  let items = Grow.ints (n * cap) in
  Grow.blit_ints t.items 0 items 0 (Array.length t.items);
  t.items <- items;
  t.cnt <- regrow t.cnt n 0;
  t.vis <- regrow t.vis n 0;
  t.order <- regrow t.order n 0;
  t.bidx <- regrow t.bidx n (-1);
  t.free <- regrow t.free n 0

let[@zero_alloc] new_block t =
  if t.nfree > 0 then begin
    t.nfree <- t.nfree - 1;
    Array.unsafe_get t.free t.nfree
  end
  else begin
    if t.nids >= Array.length t.cnt then grow_blocks t;
    let b = t.nids in
    t.nids <- b + 1;
    b
  end

(* Put block [b] at order index [k], shifting the rest. *)
let[@zero_alloc] link t k b =
  for j = t.nb - 1 downto k do
    let x = Array.unsafe_get t.order j in
    Array.unsafe_set t.order (j + 1) x;
    Array.unsafe_set t.bidx x (j + 1)
  done;
  Array.unsafe_set t.order k b;
  Array.unsafe_set t.bidx b k;
  t.nb <- t.nb + 1

let[@zero_alloc] unlink t k =
  let b = Array.unsafe_get t.order k in
  for j = k + 1 to t.nb - 1 do
    let x = Array.unsafe_get t.order j in
    Array.unsafe_set t.order (j - 1) x;
    Array.unsafe_set t.bidx x (j - 1)
  done;
  t.nb <- t.nb - 1;
  Array.unsafe_set t.bidx b (-1);
  Array.unsafe_set t.cnt b 0;
  Array.unsafe_set t.vis b 0;
  Array.unsafe_set t.free t.nfree b;
  t.nfree <- t.nfree + 1

let block_count t k = Array.unsafe_get t.cnt (Array.unsafe_get t.order k)
let get t k i = Array.unsafe_get t.items ((Array.unsafe_get t.order k * cap) + i)

(* Split the full block at order index [k] in two halves. *)
let[@zero_alloc] split t k =
  let b = Array.unsafe_get t.order k in
  let b2 = new_block t in
  let h = cap / 2 in
  let v = ref 0 in
  for i = 0 to cap - h - 1 do
    let e = Array.unsafe_get t.items ((b * cap) + h + i) in
    Array.unsafe_set t.items ((b2 * cap) + i) e;
    set_where t e b2;
    v := !v + vis_of t e
  done;
  Array.unsafe_set t.cnt b h;
  Array.unsafe_set t.cnt b2 (cap - h);
  Array.unsafe_set t.vis b (Array.unsafe_get t.vis b - !v);
  Array.unsafe_set t.vis b2 !v;
  link t (k + 1) b2;
  fen_rebuild t

let[@zero_alloc] insert t k i e vis =
  let k = ref k and i = ref i in
  if !k >= t.nb then begin
    (* A new block at the end. *)
    let b = new_block t in
    Array.unsafe_set t.cnt b 0;
    Array.unsafe_set t.vis b 0;
    link t t.nb b;
    k := t.nb - 1;
    i := 0;
    fen_rebuild t
  end
  else if block_count t !k >= cap && (!i = 0 || !i = cap) then begin
    (* At either end of a full block (appending, or prepending newest-first):
       a fresh block, so append-only use keeps blocks full. *)
    let b = new_block t in
    Array.unsafe_set t.cnt b 0;
    Array.unsafe_set t.vis b 0;
    let at = if !i = 0 then !k else !k + 1 in
    link t at b;
    k := at;
    i := 0;
    fen_rebuild t
  end
  else if block_count t !k >= cap then begin
    split t !k;
    let h = cap / 2 in
    if !i > h then begin
      k := !k + 1;
      i := !i - h
    end
  end;
  let b = Array.unsafe_get t.order !k in
  let n = Array.unsafe_get t.cnt b in
  let base = b * cap in
  for j = n - 1 downto !i do
    Array.unsafe_set t.items (base + j + 1) (Array.unsafe_get t.items (base + j))
  done;
  Array.unsafe_set t.items (base + !i) e;
  Array.unsafe_set t.cnt b (n + 1);
  set_where t e b;
  let v = if vis then 1 else 0 in
  set_vis_of t e v;
  if vis then begin
    Array.unsafe_set t.vis b (Array.unsafe_get t.vis b + 1);
    fen_add t !k 1;
    t.total <- t.total + 1
  end;
  t.len <- t.len + 1

let[@zero_alloc] index_in t b e =
  let base = b * cap in
  let i = ref 0 in
  while Array.unsafe_get t.items (base + !i) <> e do
    incr i
  done;
  !i

let[@zero_alloc] locate t e =
  let b = where t e in
  (Array.unsafe_get t.bidx b * cap) + index_in t b e

let[@zero_alloc] remove t e =
  let b = where t e in
  if b >= 0 then begin
    let k = Array.unsafe_get t.bidx b in
    let i = index_in t b e in
    let base = b * cap in
    let n = Array.unsafe_get t.cnt b in
    for j = i to n - 2 do
      Array.unsafe_set t.items (base + j) (Array.unsafe_get t.items (base + j + 1))
    done;
    Array.unsafe_set t.cnt b (n - 1);
    if vis_of t e = 1 then begin
      Array.unsafe_set t.vis b (Array.unsafe_get t.vis b - 1);
      fen_add t k (-1);
      t.total <- t.total - 1
    end;
    set_where t e (-1);
    set_vis_of t e 0;
    t.len <- t.len - 1;
    if n = 1 then begin
      unlink t k;
      fen_rebuild t
    end
  end

let[@zero_alloc] set_visible t e vis =
  let b = where t e in
  if b >= 0 then begin
    let v = if vis then 1 else 0 in
    let d = v - vis_of t e in
    if d <> 0 then begin
      set_vis_of t e v;
      Array.unsafe_set t.vis b (Array.unsafe_get t.vis b + d);
      fen_add t (Array.unsafe_get t.bidx b) d;
      t.total <- t.total + d
    end
  end

let[@zero_alloc] position t e =
  let b = where t e in
  let k = Array.unsafe_get t.bidx b in
  let base = b * cap in
  let p = ref (fen_prefix t k) and i = ref 0 in
  while Array.unsafe_get t.items (base + !i) <> e do
    p := !p + vis_of t (Array.unsafe_get t.items (base + !i));
    incr i
  done;
  !p

let[@zero_alloc] nth t n =
  (* Descend the Fenwick tree to the block holding visible position [n]. *)
  let step = ref 1 in
  while !step * 2 <= t.nb do
    step := !step * 2
  done;
  let k = ref 0 and rem = ref n in
  while !step > 0 do
    let j = !k + !step in
    if j <= t.nb && Array.unsafe_get t.fen j <= !rem then begin
      k := j;
      rem := !rem - Array.unsafe_get t.fen j
    end;
    step := !step / 2
  done;
  let b = Array.unsafe_get t.order !k in
  let base = b * cap in
  let i = ref 0 and r = ref (-1) in
  while !r < 0 do
    let e = Array.unsafe_get t.items (base + !i) in
    if vis_of t e = 1 then begin
      if !rem = 0 then r := 0 else decr rem
    end;
    if !r < 0 then incr i
  done;
  Array.unsafe_get t.items (base + !i)

let clear t =
  for k = 0 to t.nb - 1 do
    let b = t.order.(k) in
    for i = 0 to t.cnt.(b) - 1 do
      let e = t.items.((b * cap) + i) in
      set_where t e (-1);
      set_vis_of t e 0
    done
  done;
  t.nb <- 0;
  t.nfree <- 0;
  t.nids <- 0;
  t.len <- 0;
  t.total <- 0;
  fen_rebuild t

let load t (es : int array) n visible =
  clear t;
  (* Three-quarters full, so updates rarely split. *)
  let per = cap * 3 / 4 in
  let i = ref 0 in
  while !i < n do
    let b = new_block t in
    let m = Int.min per (n - !i) in
    let v = ref 0 in
    for j = 0 to m - 1 do
      let e = es.(!i + j) in
      t.items.((b * cap) + j) <- e;
      set_where t e b;
      let vi = if visible e then 1 else 0 in
      set_vis_of t e vi;
      v := !v + vi
    done;
    t.cnt.(b) <- m;
    t.vis.(b) <- !v;
    t.total <- t.total + !v;
    link t t.nb b;
    i := !i + m
  done;
  t.len <- n;
  fen_rebuild t

let recount t visible =
  t.total <- 0;
  for k = 0 to t.nb - 1 do
    let b = t.order.(k) in
    let v = ref 0 in
    for i = 0 to t.cnt.(b) - 1 do
      let e = t.items.((b * cap) + i) in
      let vi = if visible e then 1 else 0 in
      set_vis_of t e vi;
      v := !v + vi
    done;
    t.vis.(b) <- !v;
    t.total <- t.total + !v
  done;
  fen_rebuild t
