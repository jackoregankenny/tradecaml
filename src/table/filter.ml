(* [needles] holds each Contains predicate lower-cased once, so matching
   never allocates; [active] and [text_cols] are subsets of schema indices.
   [preds] and [needles] each have one slot per schema column. *)

type t = {
  cols : Schema.column array;
  preds : Schema.pred option array;
  needles : string array;
  mutable active : int array;
  text_cols : int array;
  mutable words : string array;
  mutable search_ : string;
}

let create cols =
  let n = Array.length cols in
  let text c = not (Schema.is_num cols.(c)) in
  { cols; preds = Array.make n None; needles = Array.make n ""; active = [||];
    text_cols = Array.of_list (List.filter text (List.init n Fun.id)); words = [||]; search_ = "" }

(* The arrays in a predicate are the caller's. Copy them on the way in and out. *)
let own (p : Schema.pred) =
  match p with
  | One_of a -> Schema.One_of (Array.copy a)
  | Any_of a -> Any_of (Array.copy a)
  | Eq _ | Lt _ | Gt _ | Between _ | Is _ | Contains _ -> p

let get t c = Option.map own t.preds.(c)
let search t = t.search_

let set t c p =
  (match p with
  | Some p when not (Schema.pred_fits t.cols.(c) p) -> invalid_arg ("Filter.set: " ^ t.cols.(c).name)
  | _ -> ());
  t.preds.(c) <- Option.map own p;
  t.needles.(c) <- (match p with Some (Contains s) -> String.lowercase_ascii s | _ -> "");
  t.active <- Array.of_list (List.filter (fun c -> Option.is_some t.preds.(c)) (List.init (Array.length t.cols) Fun.id))

let set_search t s =
  t.search_ <- s;
  let words = String.split_on_char ' ' (String.lowercase_ascii s) in
  t.words <- Array.of_list (List.filter (fun w -> String.length w > 0) words)

let iter_inputs t f =
  Array.iter f t.active;
  if Array.length t.words > 0 then Array.iter f t.text_cols

(* ---- Evaluation ---- *)

let[@inline always] num_ok (p : Schema.pred) (v : float) =
  match p with
  | Eq x -> v = x
  | Lt x -> v < x
  | Gt x -> v > x
  | Between (a, b) -> a <= v && v <= b
  | One_of a ->
      let hit = ref false in
      for i = 0 to Array.length a - 1 do
        if Array.unsafe_get a i = v then hit := true
      done;
      !hit
  | Is _ | Any_of _ | Contains _ -> false

let[@zero_alloc] text_ok (p : Schema.pred) s needle =
  match p with
  | Is x -> Value.text_eq s x
  | Any_of a ->
      let hit = ref false in
      for i = 0 to Array.length a - 1 do
        if Value.text_eq s (Array.unsafe_get a i) then hit := true
      done;
      !hit
  | Contains _ -> Value.contains s needle
  | Eq _ | Lt _ | Gt _ | Between _ | One_of _ -> false

let[@zero_alloc] holds t src c r =
  match Array.unsafe_get t.preds c with
  | None -> true
  | Some p -> (
      match (Array.unsafe_get t.cols c).field with
      | Num f -> num_ok p (Source.unsafe_num src f r)
      | Str f -> text_ok p (Source.unsafe_text src f r) (Array.unsafe_get t.needles c))

let[@zero_alloc] [@inline] found_in t src r word j =
  match (Array.unsafe_get t.cols (Array.unsafe_get t.text_cols j)).field with
  | Str f -> Value.contains (Source.unsafe_text src f r) word
  | Num _ -> false

(* Loops stop at the first answer: this runs per row on every filter change. *)
let[@zero_alloc] found t src r word =
  let hit = ref false and j = ref 0 in
  while (not !hit) && !j < Array.length t.text_cols do
    hit := found_in t src r word !j;
    incr j
  done;
  !hit

let[@zero_alloc] [@inline] passes t src r =
  let ok = ref true in
  if Array.length t.active = 1 then ok := holds t src (Array.unsafe_get t.active 0) r
  else begin
    let k = ref 0 in
    while !ok && !k < Array.length t.active do
      ok := holds t src (Array.unsafe_get t.active !k) r;
      incr k
    done
  end;
  let k = ref 0 in
  while !ok && !k < Array.length t.words do
    ok := found t src r (Array.unsafe_get t.words !k);
    incr k
  done;
  !ok
