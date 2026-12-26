(* Groups are columns of arrays by id. [table] holds group ids (-1 empty),
   at most half full; a group's slot is found by hashing (parent, key).
   The power-of-two mask bounds each probe. Group arrays grow together
   before issuing an id in [0,n). The root has level 0, each child adds
   one level up to the field count. Only non-root ids index fields. *)

type t = {
  src : Source.t;
  mutable fields : Schema.field array;
  mutable n : int;
  mutable parent_ : int array;
  mutable level_ : int array;
  mutable num : Float.Array.t;
  mutable str : string array;
  mutable members : int array;
  mutable passing_ : int array;
  mutable coll : int array;
  mutable ver : int array;
  mutable clock : int;
  mutable table : int array;
}

let levels t = Array.length t.fields
let count t = t.n
let[@inline] parent t g = Array.unsafe_get t.parent_ g
let[@inline] level t g = Array.unsafe_get t.level_ g
let[@inline always] key_num t g = Float.Array.unsafe_get t.num g
let[@inline] key_str t g = Array.unsafe_get t.str g
let passing t g = t.passing_.(g)
let collapsed t g = g > 0 && g < t.n && t.coll.(g) = 1
let version t g = t.ver.(g)

let[@inline always] ancestor t g l =
  let g = ref g in
  while level t !g > l do
    g := parent t !g
  done;
  !g

let[@zero_alloc] [@inline] touch t g =
  t.clock <- t.clock + 1;
  Array.unsafe_set t.ver g t.clock

(* ---- Growth, by half again, through [Grow] ---- *)

let[@zero_alloc] [@inline never] grow t =
  let n = Grow.next ~have:(Array.length t.parent_) ~need:(t.n + 1) in
  let keep a fill = Grow.ints_keep a n ~fill in
  t.num <- Grow.floats_keep t.num (Float.Array.length t.num) n;
  t.str <- Grow.strings_keep t.str n;
  t.parent_ <- keep t.parent_ (-1);
  t.level_ <- keep t.level_ 0;
  t.members <- keep t.members 0;
  t.passing_ <- keep t.passing_ 0;
  t.coll <- keep t.coll 0;
  t.ver <- keep t.ver 0

(* ---- Keys ---- *)

let[@inline always] mix h parent = ((h lxor (parent * 0x1E3779B1)) * 0x05EBCA6B) lxor (h lsr 13)

let[@zero_alloc] row_hash t parent l r =
  match Array.unsafe_get t.fields (l - 1) with
  | Schema.Num f -> mix (Value.num_hash (Source.unsafe_num t.src f r)) parent
  | Schema.Str f -> mix (Value.text_hash (Source.unsafe_text t.src f r)) parent

let[@zero_alloc] group_hash t g =
  match Array.unsafe_get t.fields (level t g - 1) with
  | Schema.Num _ -> mix (Value.num_hash (key_num t g)) (parent t g)
  | Schema.Str _ -> mix (Value.text_hash (key_str t g)) (parent t g)

let[@zero_alloc] holds t g parent_g r =
  parent t g = parent_g
  &&
  match Array.unsafe_get t.fields (level t g - 1) with
  | Schema.Num f -> Value.num_eq (key_num t g) (Source.unsafe_num t.src f r)
  | Schema.Str f -> Value.text_eq (key_str t g) (Source.unsafe_text t.src f r)

(* ---- The table ---- *)

let[@zero_alloc] free_slot t h =
  let mask = Array.length t.table - 1 in
  let i = ref (h land mask) in
  while Array.unsafe_get t.table !i >= 0 do
    i := (!i + 1) land mask
  done;
  !i

(* Doubling when half full. *)
let[@zero_alloc] [@inline never] rehash t =
  t.table <- Grow.ints_keep [||] (2 * Array.length t.table) ~fill:(-1);
  for g = 1 to t.n - 1 do
    Array.unsafe_set t.table (free_slot t (group_hash t g)) g
  done

let[@zero_alloc] make t parent_g r =
  if t.n >= Array.length t.parent_ then grow t;
  let g = t.n and l = level t parent_g + 1 in
  t.n <- g + 1;
  Array.unsafe_set t.parent_ g parent_g;
  Array.unsafe_set t.level_ g l;
  (match Array.unsafe_get t.fields (l - 1) with
  | Schema.Num f -> Float.Array.unsafe_set t.num g (Source.unsafe_num t.src f r)
  | Schema.Str f -> Array.unsafe_set t.str g (Source.unsafe_text t.src f r));
  Array.unsafe_set t.members g 0;
  Array.unsafe_set t.passing_ g 0;
  Array.unsafe_set t.coll g 0;
  touch t g;
  g

let[@zero_alloc] child t parent_g r =
  let mask = Array.length t.table - 1 in
  let i = ref (row_hash t parent_g (level t parent_g + 1) r land mask) in
  while Array.unsafe_get t.table !i >= 0 && not (holds t (Array.unsafe_get t.table !i) parent_g r) do
    i := (!i + 1) land mask
  done;
  let g = Array.unsafe_get t.table !i in
  if g >= 0 then g
  else begin
    let g = make t parent_g r in
    Array.unsafe_set t.table !i g;
    if 2 * t.n > Array.length t.table then rehash t;
    g
  end

(* ---- Membership and state ---- *)

let[@zero_alloc] [@inline] bump (a : int array) g d =
  let v = Array.unsafe_get a g + d in
  Array.unsafe_set a g v;
  v

let[@zero_alloc] [@inline] join t g = bump t.members g 1 = 1
let[@zero_alloc] [@inline] leave t g = bump t.members g (-1) = 0
let[@zero_alloc] [@inline] pass_in t g = bump t.passing_ g 1 = 1
let[@zero_alloc] [@inline] pass_out t g = bump t.passing_ g (-1) = 0
let clear_passing t = Array.fill t.passing_ 0 t.n 0
let set_collapsed t g v = t.coll.(g) <- (if v then 1 else 0)

let[@zero_alloc] [@inline] hidden t g =
  let g = ref g and h = ref false in
  while (not !h) && !g > 0 do
    h := Array.unsafe_get t.coll !g = 1;
    g := parent t !g
  done;
  !h

let reset t fields =
  t.fields <- fields;
  t.n <- 1;
  Array.fill t.table 0 (Array.length t.table) (-1);
  t.members.(0) <- 0;
  t.passing_.(0) <- 0

let create src =
  let t =
    { src; fields = [||]; n = 1; parent_ = [||]; level_ = [||]; num = Float.Array.make 0 0.; str = [||];
      members = [||]; passing_ = [||]; coll = [||]; ver = [||]; clock = 0; table = Array.make 64 (-1) }
  in
  grow t;
  touch t 0;
  t
