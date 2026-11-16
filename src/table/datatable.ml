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
      unless a group above is collapsed. Taking it out undoes this. *)

type order = Oldest_first | Newest_first
type format = Tsv | Csv

type t = {
  cols : Schema.column array;
  src : Source.t;
  win : bool;
  newest : bool;
  entries : Entries.t;
  groups : Groups.t;
  aggs : Aggs.t;
  filter_ : Filter.t;
  order : Order.t;
  cols_layout : Layout.t;
  flash : Flash.t;
  selection : Selection.t;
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
  mutable current_ : int; (* an entry, or [none] *)
}

let none = max_int
let layout t = t.cols_layout
let assoc (c : int) l = List.find_map (fun (k, x) -> if k = c then Some x else None) l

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

(* Growth by half again at least: rare, hence assumed allocation-free. *)
let[@zero_alloc assume] [@inline never] grow_rows t n =
  let n = Int.max n (Array.length t.pass * 3 / 2) in
  let ints a =
    let b = Array.make n 0 in
    Array.blit a 0 b 0 (Array.length a);
    b
  in
  t.pass <- ints t.pass;
  t.leaf <- ints t.leaf;
  t.ver <- ints t.ver

let[@zero_alloc] reserve_rows t n =
  if n > Array.length t.pass then grow_rows t n;
  Aggs.reserve t.aggs ~rows:n ~groups:0;
  Entries.reserve t.entries ~rows:n ~groups:0

let[@zero_alloc] appended t =
  let n = Source.length t.src in
  if t.win then t.known <- n
  else begin
    reserve_rows t n;
    while t.known < n do
      t.known <- t.known + 1;
      place t (t.known - 1)
    done
  end

let[@zero_alloc] changed t r =
  if (not t.win) && r >= 0 && r < t.known then begin
    unplace t r;
    place t r
  end

(* A write re-places its row only if the field decides placement. *)
let[@zero_alloc] after_write t r used = if (not t.win) && r < t.known then if used then changed t r else stamp t r

let[@zero_alloc] set_num t ~row ~col v ~now =
  match (Array.unsafe_get t.cols col).field with
  | Str _ -> invalid_arg "Datatable.set_num: a text column"
  | Num f ->
      let old = Source.num t.src f row and x = Float_u.to_float v in
      Source.set_num t.src ~row ~field:f x;
      if not (Value.num_eq old x) then Flash.record t.flash ~row ~col ~dir:(Value.num_cmp 1 x old) now;
      after_write t row (Array.unsafe_get t.num_used f)

let[@zero_alloc] set_text t ~row ~col v ~now =
  match (Array.unsafe_get t.cols col).field with
  | Num _ -> invalid_arg "Datatable.set_text: a numeric column"
  | Str f ->
      let old = Source.text t.src f row in
      Source.set_text t.src ~row ~field:f v;
      if not (Value.text_eq old v) then Flash.record t.flash ~row ~col ~dir:0 now;
      after_write t row (Array.unsafe_get t.str_used f)

let changed_at t ~row ~col = Flash.time t.flash ~row ~col
let change_dir t ~row ~col = Flash.dir t.flash ~row ~col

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
  Entries.recount t.entries (visible t)

let resort t =
  let es = Entries.to_array t.entries in
  Array.stable_sort (cmp t) es;
  Entries.load t.entries es

(* Groups from scratch, then every entry sorted. Collapsed state goes with
   the old groups. *)
let regroup t =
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

(* A windowed source isn't held, so nothing can be filtered or sorted
   here: drop its cache and ask for the screen again. *)
let rebuild t how =
  note_inputs t;
  if t.win then begin
    Source.invalidate t.src;
    Source.want t.src ~lo:(t.top_ - t.height) ~hi:(t.top_ + (2 * t.height))
  end
  else how t

let refresh t =
  for r = 0 to t.known - 1 do
    stamp t r
  done;
  appended t;
  rebuild t regroup

(* ---- Creation and view state ---- *)

let create ?(order = Oldest_first) cols src =
  Array.iter (Schema.check ~nums:(Source.nums src) ~texts:(Source.texts src)) cols;
  let newest = match order with Newest_first -> true | Oldest_first -> false in
  let t =
    { cols; src; win = Source.is_windowed src; newest; entries = Entries.create (); groups = Groups.create src;
      aggs = Aggs.create cols; filter_ = Filter.create cols; order = Order.create cols ~newest;
      cols_layout = Layout.create cols; flash = Flash.create (Array.length cols); selection = Selection.create ();
      known = 0; pass = [||]; leaf = [||]; ver = [||]; clock = 0; num_used = Array.make (Source.nums src) false;
      str_used = Array.make (Source.texts src) false; top_ = 0; height = 0; follow_ = false; current_ = none }
  in
  reserve_groups t;
  appended t;
  t

let filter t c = Filter.get t.filter_ c
let search t = Filter.search t.filter_
let sort t = Order.sort t.order
let groups t = Order.groups t.order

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

(* ---- Reading ---- *)

let[@zero_alloc] rows t = if t.win then Source.length t.src else Entries.visible t.entries
let[@zero_alloc] row t i = if t.win then i else Entries.nth t.entries i

let[@zero_alloc] find t e =
  if t.win then if e >= 0 && e < Source.length t.src then e else -1
  else if Entries.is_visible t.entries e then Entries.position t.entries e
  else -1

let[@zero_alloc] version t i =
  if t.win then Source.stamp t.src i
  else
    let e = Entries.nth t.entries i in
    if e >= 0 then Array.unsafe_get t.ver e else Groups.version t.groups (-1 - e)

(* ---- Groups ---- *)

let group_level t g = Groups.level t.groups g
let group_parent t g = Groups.parent t.groups g
let level_index t g = List.nth (groups t) (Groups.level t.groups g - 1)
let level_column t g = t.cols.(level_index t g)

let group_key t g =
  let c = level_column t g in
  match c.field with
  | Str _ -> Groups.key_str t.groups g
  | Num _ -> Schema.format ~plain:false c.kind (Groups.key_num t.groups g)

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

let settle t g = if Aggs.dirty t.aggs g then Aggs.settle t.aggs g (iter_passing t g)

let agg_value t ~group ~col =
  if t.win then Float.nan
  else begin
    settle t group;
    Aggs.value t.aggs t.src ~group ~col ~count:(Groups.passing t.groups group)
  end

let collapsed t g = Groups.collapsed t.groups g

let set_collapsed t g v =
  if g > 0 && g < Groups.count t.groups && collapsed t g <> v then begin
    Groups.set_collapsed t.groups g v;
    Groups.touch t.groups g;
    iter_subtree t g (fun e -> show t e (visible t e))
  end

(* ---- Viewport ---- *)

let anchor t = if t.newest then 0 else Int.max 0 (rows t - t.height)
let top t = if t.follow_ then anchor t else Int.max 0 (Int.min t.top_ (rows t - 1))
let ask_for_screen t = Source.want t.src ~lo:(top t - t.height) ~hi:(top t + (2 * t.height))

let set_viewport t ~top ~height =
  t.top_ <- Int.max 0 top;
  t.height <- Int.max 0 height;
  t.follow_ <- false;
  ask_for_screen t

let set_follow t v =
  t.top_ <- anchor t;
  t.follow_ <- v;
  ask_for_screen t

(* ---- Selection ---- *)

let in_range t i = i >= 0 && i < rows t
let set_current t i = t.current_ <- (if in_range t i then row t i else none)
let current t = if t.current_ = none then -1 else find t t.current_
let clear_selection t = Selection.clear t.selection
let select_rows t a b = if in_range t a && in_range t b then Selection.add t.selection (row t a) (row t b) (-1) (-1)

let select_cells t ~row_a ~col_a ~row_b ~col_b =
  let d = Layout.display t.cols_layout in
  let col_ok c = c >= 0 && c < Array.length d in
  if in_range t row_a && in_range t row_b && col_ok col_a && col_ok col_b then
    Selection.add t.selection (row t row_a) (row t row_b) d.(col_a) d.(col_b)

let spans t =
  let width = Array.length (Layout.display t.cols_layout) in
  Selection.spans t.selection ~find:(find t) ~shown:(Layout.shown t.cols_layout) ~width

let within (a, b, c0, c1) i j = i >= a && i <= b && j >= c0 && j <= c1
let selected t ~row ~col = List.exists (fun s -> within s row col) (spans t)

(* ---- Text and export ---- *)

let last_text t g f =
  settle t g;
  let r = Aggs.last t.aggs g in
  if r >= 0 then Source.text t.src f r else ""

let header_text ~plain t g c =
  let col = t.cols.(c) in
  if g > 0 && level_index t g = c then group_key t g
  else
    match (Aggs.agg t.aggs c, col.field) with
    | None, _ -> ""
    | Some Count, _ -> Scale.Text.fixed 0 (agg_value t ~group:g ~col:c)
    | Some Last, Str f -> last_text t g f
    | Some _, _ -> Schema.format ~plain col.kind (agg_value t ~group:g ~col:c)

let text ~plain t e c =
  let col = t.cols.(c) in
  if e < 0 then header_text ~plain t (-1 - e) c
  else
    match col.field with
    | Str f -> Source.text t.src f e
    | Num f -> Schema.format ~plain col.kind (Source.num t.src f e)

let cell_text t e c = text ~plain:false t e c

(* The selection's rows and columns, or everything. *)
let chosen t ~selection =
  let sp = spans t in
  let any f = (not selection) || List.exists f sp in
  let rows = List.filter (fun i -> any (fun (a, b, _, _) -> i >= a && i <= b)) (List.init (rows t) Fun.id) in
  let shown = Array.to_list (Layout.display t.cols_layout) in
  let cols = List.filteri (fun j _ -> any (fun (_, _, c0, c1) -> j >= c0 && j <= c1)) shown in
  (rows, Array.of_list cols)

let totals t cols =
  let aggregated c = Option.is_some (Aggs.agg t.aggs c) in
  let cell i c = if aggregated c then text ~plain:true t (-1) c else if i = 0 then "Total" else "" in
  if t.win || not (Array.exists aggregated cols) then [] else [ Array.mapi cell cols ]

let export ?(selection = false) t fmt =
  let rows, cols = chosen t ~selection in
  let head = Array.map (fun c -> t.cols.(c).Schema.name) cols in
  let body = List.map (fun i -> Array.map (text ~plain:true t (row t i)) cols) rows in
  let tail = if selection then [] else totals t cols in
  Export.lines ~csv:(match fmt with Csv -> true | Tsv -> false) ((head :: body) @ tail)

(* ---- Saved views ---- *)

(* (column, setting) for each column that has one. *)
let pairs get t =
  let all = List.init (Array.length t.cols) Fun.id in
  List.filter_map (fun c -> Option.map (fun x -> (c, x)) (get c)) all

let view t : Saved.view =
  let l = t.cols_layout in
  let column c = (c, Layout.width l c, Layout.pin l c, Layout.hidden l c) in
  { columns = List.map column (Array.to_list (Layout.order l)); sort = sort t; groups = groups t;
    aggs = pairs (Aggs.agg t.aggs) t; filters = pairs (filter t) t }

let save t = Saved.to_string t.cols (view t)

let apply_layout l (v : Saved.view) =
  let apply (c, w, p, h) =
    Layout.set_width l ~col:c w;
    Layout.set_pin l ~col:c p;
    Layout.set_hidden l ~col:c h
  in
  List.iter apply v.columns;
  Layout.reorder l (List.map (fun (c, _, _, _) -> c) v.columns)

(* A view replaces filters, sort, grouping and aggregates outright, then
   rebuilds once. *)
let restore t s =
  let v = Saved.of_string t.cols s in
  apply_layout t.cols_layout v;
  Array.iteri (fun c _ -> Filter.set t.filter_ c (assoc c v.filters)) t.cols;
  Order.set_sort t.order v.sort;
  Order.set_groups t.order v.groups;
  configure_aggs t (Array.init (Array.length t.cols) (fun c -> assoc c v.aggs));
  rebuild t regroup
