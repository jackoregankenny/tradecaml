(* Datatable composes the parts. Two invariants carry everything:

   1. Visible rows. [entries] holds every placed source row and the header
      of every group with members, in [Order]. An entry is visible when it
      passes the filters (a header: its group has a passing row) and no
      group above it is collapsed. So [rows] is the visible count and [row i]
      the visible entry at [i]; a filter or a collapse only re-marks entries.

   2. Incremental placement. What a row contributed when it was placed (its
      leaf group, whether it passed, its aggregate values) is remembered,
      so it can be taken out without its old values, which the caller may
      already have overwritten. Placing row r: join its groups (a new
      group's header goes in, hidden); if r passes, count it into each
      group up to the totals (a group whose passing count leaves zero shows
      its header); insert r by binary search under [Order.compare]; show it
      unless a group above is collapsed. Taking it out undoes this.

   Row arrays are reserved together before [known] advances. Schema fields
   are checked against the source once and the column array is private.
   Each leaf is root or an id from the current grouping. *)

module Source = Source.Checked

type order = Oldest_first | Newest_first

type view = {
  filters : Schema.pred option array;
  search : string;
  sort : (int * Schema.dir) list;
  groups : int list;
  aggs : Schema.agg option array;
}

type t = {
  cols : Schema.column array;
  src : Source.t;
  newest : bool;
  entries : Entries.t;
  groups : Groups.t;
  aggs : Aggs.t;
  filter_ : Filter.t;
  order : Order.t;
  mutable known : int; (* rows placed *)
  mutable pass : int array; (* row -> 1 if it passed when placed *)
  mutable leaf : int array; (* row -> its innermost group *)
  mutable ver : int array; (* row -> version *)
  mutable clock : int;
  num_used : bool array; (* numeric field -> read by a filter, the order or an aggregate *)
  str_used : bool array;
  mutable top_ : int;
  mutable height : int;
  mutable follow_ : bool;
  mutable epoch : int; (* regroupings: header ids before one mean nothing after *)
}

let columns t = Array.copy t.cols
let group_epoch t = t.epoch

let[@zero_alloc] stamp t r =
  t.clock <- t.clock + 1;
  Array.unsafe_set t.ver r t.clock
(* ---- Visibility ---- *)

let[@zero_alloc] row_visible t r =
  Array.unsafe_get t.pass r = 1 && not (Groups.hidden t.groups (Array.unsafe_get t.leaf r))

let[@zero_alloc] header_visible t g =
  Groups.passing t.groups g > 0 && not (Groups.hidden t.groups (Groups.parent t.groups g))

let[@zero_alloc] visible t e = if e >= 0 then row_visible t e else header_visible t (-1 - e)

(* Entries appearing or leaving above the screen move [top], so the rows
   on screen stay put, unless following, where the anchor decides. *)
let[@zero_alloc] show t e v =
  let es = t.entries in
  if Entries.mem es e && Entries.is_visible es e <> v then begin
    let away = (not t.follow_) && t.top_ > 0 in
    if away && (not v) && Entries.position es e < t.top_ then t.top_ <- t.top_ - 1;
    Entries.set_visible es e v;
    if away && v && Entries.position es e <= t.top_ then t.top_ <- t.top_ + 1
  end

(* ---- Placement ---- *)

let[@zero_alloc] cmp t a b = Order.compare t.order t.src t.groups a b

(* The first block whose last entry sorts after [e], else the last block. *)
let[@zero_alloc] block_for t e =
  let es = t.entries in
  let lo = ref 0 and hi = ref (Entries.blocks es - 1) in
  while !lo < !hi do
    let mid = (!lo + !hi) / 2 in
    if cmp t (Entries.get es mid (Entries.block_length es mid - 1)) e > 0 then hi := mid else lo := mid + 1
  done;
  !lo

(* The first index in block [k] whose entry sorts after [e]. *)
let[@zero_alloc] index_for t k e =
  let es = t.entries in
  let lo = ref 0 and hi = ref (Entries.block_length es k) in
  while !lo < !hi do
    let mid = (!lo + !hi) / 2 in
    if cmp t (Entries.get es k mid) e > 0 then hi := mid else lo := mid + 1
  done;
  !lo

let[@zero_alloc] insert t e =
  if Entries.blocks t.entries = 0 then Entries.insert t.entries 0 0 e
  else
    let k = block_for t e in
    Entries.insert t.entries k (index_for t k e) e

let[@zero_alloc] reserve_groups t =
  let n = Groups.count t.groups in
  Aggs.reserve t.aggs ~rows:0 ~groups:n;
  Entries.reserve t.entries ~rows:0 ~groups:n

(* A group gaining its first member starts with empty aggregates and, if
   [headers], gets its header (hidden until a row passes). *)
let[@zero_alloc] first_member t g headers =
  Aggs.clear t.aggs g;
  if headers then insert t (-1 - g)

(* Join row [r]'s groups; return its leaf. *)
let[@zero_alloc] join t r headers =
  let g = ref 0 in
  for _ = 1 to Groups.levels t.groups do
    g := Groups.child t.groups !g r;
    reserve_groups t;
    if Groups.join t.groups !g then first_member t !g headers
  done;
  !g

let[@zero_alloc] leave t leaf =
  let g = ref leaf in
  while !g > 0 do
    if Groups.leave t.groups !g then Entries.remove t.entries (-1 - !g);
    g := Groups.parent t.groups !g
  done

(* Count passing row [r] into [leaf] and up. [reveal]: show a header that
   gains its first passing row (bulk rebuilds re-mark everything after). *)
let[@zero_alloc] count_in t r leaf reveal =
  Aggs.take t.aggs t.src r;
  let g = ref leaf in
  while !g >= 0 do
    let first = Groups.pass_in t.groups !g in
    Aggs.add t.aggs r !g;
    Groups.touch t.groups !g;
    if reveal && first && !g > 0 then show t (-1 - !g) (header_visible t !g);
    g := Groups.parent t.groups !g
  done

let[@zero_alloc] count_out t r leaf =
  let g = ref leaf in
  while !g >= 0 do
    Aggs.remove t.aggs r !g;
    if Groups.pass_out t.groups !g then begin
      Aggs.clear t.aggs !g;
      if !g > 0 then show t (-1 - !g) false
    end;
    Groups.touch t.groups !g;
    g := Groups.parent t.groups !g
  done

let[@zero_alloc] place t r =
  let leaf = join t r true and p = Filter.passes t.filter_ t.src r in
  Array.unsafe_set t.leaf r leaf;
  Array.unsafe_set t.pass r (if p then 1 else 0);
  if p then count_in t r leaf true;
  insert t r;
  show t r (row_visible t r);
  stamp t r

let[@zero_alloc] unplace t r =
  let leaf = Array.unsafe_get t.leaf r in
  if Array.unsafe_get t.pass r = 1 then count_out t r leaf;
  Entries.remove t.entries r;
  leave t leaf

(* Growth by half again, through [Grow]. *)
let[@zero_alloc] [@inline never] grow_rows t n =
  let n = Grow.next ~have:(Array.length t.pass) ~need:n in
  t.pass <- Grow.ints_keep t.pass n ~fill:0;
  t.leaf <- Grow.ints_keep t.leaf n ~fill:0;
  t.ver <- Grow.ints_keep t.ver n ~fill:0

let[@zero_alloc] reserve_rows t n =
  if n > Array.length t.pass then grow_rows t n;
  Aggs.reserve t.aggs ~rows:n ~groups:0;
  Entries.reserve t.entries ~rows:n ~groups:0

let[@zero_alloc] appended t =
  let n = Source.length t.src in
  reserve_rows t n;
  while t.known < n do
    t.known <- t.known + 1;
    place t (t.known - 1)
  done

let[@inline] clamp_top t i = Int.max 0 (Int.min i (Entries.visible t.entries - 1))

let[@zero_alloc] changed t r =
  if r >= 0 && r < t.known then begin
    (* Removing and reinserting the same row can also remove and reinsert
       its headers. Anchor once across the whole edit, not each half. *)
    if t.follow_ || t.top_ = 0 then (unplace t r; place t r)
    else begin
      let i = t.top_ in
      let e = Entries.nth t.entries i in
      t.top_ <- 0;
      unplace t r;
      place t r;
      t.top_ <- (if Entries.is_visible t.entries e then Entries.position t.entries e else clamp_top t i)
    end
  end

(* A write re-places its row only if the field decides placement. *)
let[@zero_alloc] after_write t r used = if r < t.known then if used then changed t r else stamp t r

(* Writing the value a cell already holds does nothing: feeds repeat. *)
let[@zero_alloc] set_num t ~row ~col v =
  match t.cols.(col).field with
  | Str _ -> invalid_arg "Datatable.set_num: a text column"
  | Num f ->
      let x = Float_u.to_float v in
      if not (Value.num_eq (Source.num t.src f row) x) then begin
        Source.set_num t.src ~row ~field:f x;
        after_write t row (Array.unsafe_get t.num_used f)
      end

let[@zero_alloc] set_text t ~row ~col v =
  match t.cols.(col).field with
  | Num _ -> invalid_arg "Datatable.set_text: a numeric column"
  | Str f ->
      if not (Value.text_eq (Source.text t.src f row) v) then begin
        Source.set_text t.src ~row ~field:f v;
        after_write t row (Array.unsafe_get t.str_used f)
      end

(* ---- Rebuilding: the slow paths behind view changes ---- *)

let note_inputs t =
  Array.fill t.num_used 0 (Array.length t.num_used) false;
  Array.fill t.str_used 0 (Array.length t.str_used) false;
  let use c = match t.cols.(c).field with Num f -> t.num_used.(f) <- true | Str f -> t.str_used.(f) <- true in
  Filter.iter_inputs t.filter_ use;
  Order.iter_inputs t.order use;
  Aggs.iter_inputs t.aggs use

(* Recount every group's passing rows and aggregates. O(n). *)
let tally t =
  Groups.clear_passing t.groups;
  for g = 0 to Groups.count t.groups - 1 do
    Aggs.clear t.aggs g;
    Groups.touch t.groups g
  done;
  for r = 0 to t.known - 1 do
    let p = Filter.passes t.filter_ t.src r in
    t.pass.(r) <- (if p then 1 else 0);
    if p then count_in t r t.leaf.(r) false
  done

let refilter t =
  tally t;
  if Groups.levels t.groups = 0 then Entries.recount_rows t.entries t.pass
  else Entries.recount t.entries (visible t)

let resort t =
  let es = Entries.to_array t.entries in
  Array.stable_sort (cmp t) es;
  Entries.load t.entries es

(* Groups from scratch, then every entry sorted. Collapsed state and
   header ids go with the old groups. *)
let regroup t =
  t.epoch <- t.epoch + 1;
  Groups.reset t.groups (Order.level_fields t.order);
  for r = 0 to t.known - 1 do
    t.leaf.(r) <- join t r false
  done;
  let headers = Array.init (Groups.count t.groups - 1) (fun i -> -1 - (i + 1)) in
  let es = Array.append (Array.init t.known Fun.id) headers in
  tally t;
  Array.stable_sort (cmp t) es;
  Entries.load t.entries es;
  Entries.recount t.entries (visible t)

let rebuild t how =
  note_inputs t;
  how t;
  t.top_ <- clamp_top t t.top_

let refresh t =
  for r = 0 to t.known - 1 do
    stamp t r
  done;
  appended t;
  rebuild t regroup

let sync t ~first_edit =
  let last = t.known - 1 in
  if first_edit < last then refresh t
  else begin
    if first_edit = last then changed t last;
    appended t
  end

(* ---- Creation and view state ---- *)

let check_names cols =
  Array.iteri
    (fun i (c : Schema.column) ->
      for j = 0 to i - 1 do
        if String.equal cols.(j).Schema.name c.name then invalid_arg ("Datatable.create: two columns " ^ c.name)
      done)
    cols

let create ?(order = Oldest_first) ?(block = 64) cols src =
  let cols = Array.copy cols in
  check_names cols;
  Array.iter (Schema.check ~nums:(Source.nums src) ~texts:(Source.texts src)) cols;
  let newest = match order with Newest_first -> true | Oldest_first -> false in
  let t =
    { cols; src; newest; entries = Entries.create ~block; groups = Groups.create src; aggs = Aggs.create cols;
      filter_ = Filter.create cols; order = Order.create cols ~newest; known = 0; pass = [||]; leaf = [||];
      ver = [||]; clock = 0; num_used = Array.make (Source.nums src) false;
      str_used = Array.make (Source.texts src) false; top_ = 0; height = 0; follow_ = false; epoch = 0 }
  in
  (* With no keys or predicates yet, placement is already known. Keep
     row stamps and totals in source order even for newest-first display. *)
  reserve_groups t;
  let n = Source.length src in
  reserve_rows t n;
  t.known <- n;
  for r = 0 to n - 1 do
    t.pass.(r) <- 1;
    count_in t r 0 false;
    stamp t r
  done;
  Entries.init_rows t.entries ~newest n;
  t

let set_filter t ~col p =
  Filter.set t.filter_ col p;
  rebuild t refilter

let set_search t s =
  Filter.set_search t.filter_ s;
  rebuild t refilter

let set_sort t keys =
  Order.set_sort t.order keys;
  rebuild t resort

let set_group t cols =
  Order.set_groups t.order cols;
  rebuild t regroup

let configure_aggs t aggs =
  Aggs.configure t.aggs aggs;
  Aggs.reserve t.aggs ~rows:(Array.length t.pass) ~groups:(Groups.count t.groups)

let set_agg t ~col a =
  let aggs = Array.init (Array.length t.cols) (Aggs.agg t.aggs) in
  aggs.(col) <- a;
  configure_aggs t aggs;
  rebuild t tally

let view t =
  let all f = Array.init (Array.length t.cols) f in
  { filters = all (Filter.get t.filter_); search = Filter.search t.filter_; sort = Order.sort t.order;
    groups = Order.groups t.order; aggs = all (Aggs.agg t.aggs) }

(* Everything at once, then one rebuild. *)
let set_view t v =
  let n = Array.length t.cols in
  if Array.length v.filters <> n || Array.length v.aggs <> n then invalid_arg "Datatable.set_view: arrays";
  Array.iteri
    (fun c -> function
      | Some p when not (Schema.pred_fits t.cols.(c) p) -> invalid_arg ("Datatable.set_view: " ^ t.cols.(c).name)
      | _ -> ())
    v.filters;
  (* Aggregate configuration checks every slot before committing any. *)
  configure_aggs t v.aggs;
  Array.iteri (Filter.set t.filter_) v.filters;
  Filter.set_search t.filter_ v.search;
  Order.set_sort t.order v.sort;
  Order.set_groups t.order v.groups;
  rebuild t regroup

(* ---- Reading ---- *)

let[@zero_alloc] rows t = Entries.visible t.entries

let[@zero_alloc] row t i =
  if i < 0 || i >= rows t then invalid_arg "Datatable.row: out of range";
  Entries.nth t.entries i

let[@zero_alloc] window t ~top buf =
  if top < 0 then invalid_arg "Datatable.window: negative top";
  Entries.fill t.entries top buf

let[@zero_alloc] find t e = if Entries.is_visible t.entries e then Entries.position t.entries e else -1

let[@zero_alloc] version_of t e =
  if e >= 0 then
    if e < t.known then Array.unsafe_get t.ver e else invalid_arg "Datatable.version_of: not a row"
  else if -1 - e < Groups.count t.groups then Groups.version t.groups (-1 - e)
  else invalid_arg "Datatable.version_of: not a group"

(* ---- Groups ---- *)

let check_group t g =
  if g < 0 || g >= Groups.count t.groups then invalid_arg "Datatable: group out of range"

let group_level t g = check_group t g; Groups.level t.groups g
let group_parent t g = check_group t g; Groups.parent t.groups g
let level_index t g = List.nth (Order.groups t.order) (Groups.level t.groups g - 1)
let level_column t g = t.cols.(level_index t g)

let format_key ~plain t g =
  check_group t g;
  if g = 0 then invalid_arg "Datatable.group_key: totals";
  let c = level_column t g in
  match c.field with
  | Str _ -> Groups.key_str t.groups g
  | Num _ -> Schema.format ~plain c.kind (Groups.key_num t.groups g)

let group_key t g = format_key ~plain:false t g

let in_subtree t g e =
  let l = Groups.level t.groups g and gs = t.groups in
  if e >= 0 then Groups.ancestor gs t.leaf.(e) l = g
  else Groups.level gs (-1 - e) > l && Groups.ancestor gs (-1 - e) l = g

(* [f] on each entry of [g]'s subtree: by the order, the run after its header. *)
let iter_subtree t g f =
  let visit e = in_subtree t g e && (f e; true) in
  if Entries.mem t.entries (-1 - g) then Entries.iter_after t.entries (-1 - g) visit

let iter_passing t g f =
  let f r = if r >= 0 && t.pass.(r) = 1 then f r in
  if g = 0 then for r = 0 to t.known - 1 do f r done else iter_subtree t g f

let settle t g =
  if Aggs.stale t.aggs g ~count:(Groups.passing t.groups g) then Aggs.settle t.aggs g (iter_passing t g)

let agg_value t ~group ~col =
  if group < 0 || group >= Groups.count t.groups || col < 0 || col >= Array.length t.cols then
    invalid_arg "Datatable.agg_value: out of range";
  settle t group;
  Aggs.value t.aggs t.src ~group ~col ~count:(Groups.passing t.groups group)

let collapsed t g = Groups.collapsed t.groups g

let set_collapsed t g v =
  if g > 0 && g < Groups.count t.groups && collapsed t g <> v then begin
    Groups.set_collapsed t.groups g v;
    Groups.touch t.groups g;
    iter_subtree t g (fun e -> show t e (visible t e));
    t.top_ <- clamp_top t t.top_
  end

(* ---- Viewport ---- *)

let anchor t = if t.newest then 0 else Int.max 0 (rows t - t.height)
let top t = if t.follow_ then anchor t else t.top_

let set_viewport t ~top ~height =
  t.top_ <- clamp_top t top;
  t.height <- Int.max 0 height;
  t.follow_ <- false

let set_follow t v =
  if t.follow_ then t.top_ <- clamp_top t (anchor t);
  t.follow_ <- v

(* ---- Text ---- *)

let last_text t g f =
  settle t g;
  let r = Aggs.last t.aggs g in
  if r >= 0 then Source.text t.src f r else ""

let header_text ~plain t g c =
  let col = t.cols.(c) in
  if g > 0 && level_index t g = c then format_key ~plain t g
  else
    match (Aggs.agg t.aggs c, col.field) with
    | None, _ -> ""
    | Some Count, _ -> Scale.Text.fixed 0 (agg_value t ~group:g ~col:c)
    | Some Last, Str f -> last_text t g f
    | Some _, _ -> Schema.format ~plain col.kind (agg_value t ~group:g ~col:c)

let cell_text ?(plain = false) t e c =
  let col = t.cols.(c) in
  if e < 0 then (check_group t (-1 - e); header_text ~plain t (-1 - e) c)
  else
    match col.field with
    | Str f -> Source.text t.src f e
    | Num f -> Schema.format ~plain col.kind (Source.num t.src f e)
