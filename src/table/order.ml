(* Directions are ints (1 / -1) so comparing multiplies instead of matching.
   Sort and group setters keep only schema indices and build a direction
   per key. Comparisons visit levels through the shallower entry's depth,
   so a header always has the ancestor being read. *)

type t = {
  cols : Schema.column array;
  newest : bool;
  mutable sort_ : (int * Schema.dir) list;
  mutable keys : int array;
  mutable dirs : int array;
  mutable groups_ : int list;
  mutable levels : int array;
  mutable ldirs : int array;
}

let create cols ~newest =
  { cols; newest; sort_ = []; keys = [||]; dirs = [||]; groups_ = []; levels = [||]; ldirs = [||] }

let sort t = t.sort_
let groups t = t.groups_
let level_fields t = Array.map (fun c -> t.cols.(c).Schema.field) t.levels
let sign = function Schema.Asc -> 1 | Desc -> -1

let iter_inputs t f =
  Array.iter f t.keys;
  Array.iter f t.levels

(* A level's direction: the first sort key on its column's, else ascending. *)
let level_dir t c = match List.find_opt (fun (k, _) -> k = c) t.sort_ with Some (_, d) -> sign d | None -> 1

let valid t c = c >= 0 && c < Array.length t.cols

let set_sort t keys =
  t.sort_ <- List.filter (fun (c, _) -> valid t c) keys;
  t.keys <- Array.of_list (List.map fst t.sort_);
  t.dirs <- Array.of_list (List.map (fun (_, d) -> sign d) t.sort_);
  t.ldirs <- Array.map (level_dir t) t.levels

let set_groups t cs =
  t.groups_ <- List.filter (valid t) cs;
  t.levels <- Array.of_list t.groups_;
  t.ldirs <- Array.map (level_dir t) t.levels

(* ---- Comparison ---- *)

let[@inline always] depth t g e = if e >= 0 then Array.length t.levels else Groups.level g (-1 - e)

(* Entry [e]'s key at level [l]: its own value for a row, its ancestor's
   key for a header. *)
let[@inline always] num_key src g f l e =
  if e >= 0 then Source.unsafe_num src f e else Groups.key_num g (Groups.ancestor g (-1 - e) l)

let[@inline always] text_key src g f l e =
  if e >= 0 then Source.unsafe_text src f e else Groups.key_str g (Groups.ancestor g (-1 - e) l)

let[@zero_alloc] level_cmp t src g l a b =
  let d = Array.unsafe_get t.ldirs (l - 1) in
  match (Array.unsafe_get t.cols (Array.unsafe_get t.levels (l - 1))).field with
  | Num f -> Value.num_cmp d (num_key src g f l a) (num_key src g f l b)
  | Str f -> Value.text_cmp d (text_key src g f l a) (text_key src g f l b)

let[@zero_alloc] key_cmp t src k a b =
  let d = Array.unsafe_get t.dirs k in
  match (Array.unsafe_get t.cols (Array.unsafe_get t.keys k)).field with
  | Num f -> Value.num_cmp d (Source.unsafe_num src f a) (Source.unsafe_num src f b)
  | Str f -> Value.text_cmp d (Source.unsafe_text src f a) (Source.unsafe_text src f b)

let[@zero_alloc] row_cmp t src a b =
  let r = ref 0 and k = ref 0 in
  while !r = 0 && !k < Array.length t.keys do
    r := key_cmp t src !k a b;
    incr k
  done;
  if !r <> 0 then !r else if t.newest then Int.compare b a else Int.compare a b

let[@zero_alloc] compare t src g a b =
  let da = depth t g a and db = depth t g b in
  let r = ref 0 and l = ref 1 in
  while !r = 0 && !l <= Int.min da db do
    r := level_cmp t src g !l a b;
    incr l
  done;
  if !r <> 0 then !r
  else if da <> db then Int.compare da db (* the shallower is a header: first *)
  else if a < 0 || b < 0 then Int.compare a b
  else row_cmp t src a b
