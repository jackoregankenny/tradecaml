(* The scoring rule is stated in fuzzy.mli; these are its numbers. *)
let per_char = 16
let bonus = 8
let prefix_bonus = 32
let max_gap = 6

(* An unplaceable cell: far below any real score, yet safe to add small
   amounts to without overflowing a 32-bit int in JS. *)
let none = -(1 lsl 28)

type t = {
  mutable query : string;  (* lower case *)
  mutable m : int;  (* its length, read per candidate: [String.length] takes nine instructions *)
  mutable lo : int array;  (* earliest position each query character can take *)
  mutable hi : int array;  (* latest *)
  mutable pos : int array;  (* the best placement *)
  mutable dp : int array;  (* row i, column j: best score with character i at j *)
  mutable from : int array;  (* and where character i - 1 was, for it *)
  mutable heap : int array;  (* top k: (score, length, index) triples *)
}

let create () = { query = ""; m = 0; lo = [||]; hi = [||]; pos = [||]; dp = [||]; from = [||]; heap = [||] }
let[@inline] lower c = if c >= 'A' && c <= 'Z' then Char.unsafe_chr (Char.code c + 32) else c

let set_query t s =
  let m = String.length s in
  t.query <- String.lowercase_ascii s;
  t.m <- m;
  t.lo <- Array.make m 0;
  t.hi <- Array.make m 0;
  t.pos <- Array.make m 0

(* [q] is the query, passed in rather than read from [t] so that loops hold
   it in a register: a mutable field is reloaded on every access. *)
let[@inline] hits q c j i = Char.equal (lower (String.unsafe_get c j)) (String.unsafe_get q i)

(* Character classes by byte, so a word-start test is two loads rather
   than a chain of range tests: 0 other, 1 lower, 2 upper, 3 digit. *)
let classes =
  String.init 256 (fun i ->
      match Char.chr i with 'a' .. 'z' -> '\001' | 'A' .. 'Z' -> '\002' | '0' .. '9' -> '\003' | _ -> '\000')

let[@inline] cls c j = Char.code (String.unsafe_get classes (Char.code (String.unsafe_get c j)))

let[@zero_alloc] word_start c j =
  j = 0
  ||
  let p = cls c (j - 1) and x = cls c j in
  (x <> 0 && p = 0) || (x = 2 && p = 1)

let[@inline] start_bonus c j = if word_start c j then bonus else 0

(* Leftmost placement into [lo]; false if there is none. This and
   [rightmost] run on every candidate, so their writes skip the bounds
   check: [i < m], the length of [lo]. *)
let[@zero_alloc] [@inline] leftmost t c m n =
  let q = t.query and lo = t.lo and i = ref 0 and j = ref 0 in
  while !i < m && !j < n do
    if hits q c !j !i then (Array.unsafe_set lo !i !j; incr i);
    incr j
  done;
  !i = m

(* Rightmost placement into [hi]. Only after [leftmost] found one. *)
let[@zero_alloc] [@inline] rightmost t c =
  let q = t.query and hi = t.hi in
  let i = ref (t.m - 1) and j = ref (String.length c - 1) in
  while !i >= 0 do
    if hits q c !j !i then (Array.unsafe_set hi !i !j; decr i);
    decr j
  done

(* Only scratch growth allocates. The scoring loop reuses both arrays. *)
let[@zero_alloc assume] [@inline never] grow t need =
  let n = Int.max need (2 * Array.length t.dp) in
  t.dp <- Array.make n 0;
  t.from <- Array.make n 0

(* Every character i can only sit in [lo.(i), hi.(i)], so each row fills
   just that stretch. *)
let[@zero_alloc] [@inline] first_row t c =
  let q = t.query and dp = t.dp in
  for j = t.lo.(0) to t.hi.(0) do
    dp.(j) <- (if hits q c j 0 then per_char + start_bonus c j else none)
  done

(* Row i from row i - 1. Character i - 1 at least two places back, at k,
   costs min(g + 2, max_gap) for the gap g = j - 1 - k, and the best such
   entry is the better of two running maxima: [near], charged g + 2 (it
   costs 1 more each step), and [far], the best of row i - 1 so far,
   charged [max_gap]. Cells built on [none] stay far below any real score,
   so they need no checks. This is the inner loop, so it stays one
   function. *)
let[@zero_alloc] next_row t c i =
  let q = t.query and dp = t.dp and from = t.from and n = String.length c in
  let row = i * n and prev = (i - 1) * n and lo = t.lo.(i) in
  let plo = t.lo.(i - 1) and phi = t.hi.(i - 1) in
  let near = ref none and near_at = ref 0 and far = ref none and far_at = ref 0 in
  for j = plo + 1 to t.hi.(i) do
    let k = j - 2 in
    near := !near - 1;
    if k >= plo && k <= phi then begin
      let d = dp.(prev + k) in
      if d - 3 > !near then (near := d - 3; near_at := k);
      if d > !far then (far := d; far_at := k)
    end;
    if j >= lo then begin
      let follow = if j - 1 <= phi then dp.(prev + j - 1) + bonus else none in
      let close = !near >= !far - max_gap in
      let jump = (if close then !near else !far - max_gap) + start_bonus c j in
      if not (hits q c j i) then dp.(row + j) <- none
      else if follow >= jump then (dp.(row + j) <- per_char + follow; from.(row + j) <- j - 1)
      else (dp.(row + j) <- per_char + jump; from.(row + j) <- if close then !near_at else !far_at)
    end
  done

(* The best placement's score, with its positions written into [pos]. *)
let[@zero_alloc] [@inline] trace t c =
  let n = String.length c and m = t.m in
  let last = (m - 1) * n and j = ref t.lo.(m - 1) in
  let best = ref t.dp.(last + !j) in
  for k = !j + 1 to t.hi.(m - 1) do
    if t.dp.(last + k) > !best then (best := t.dp.(last + k); j := k)
  done;
  for i = m - 1 downto 0 do
    t.pos.(i) <- !j;
    if i > 0 then j := t.from.((i * n) + !j)
  done;
  !best

(* Not inlined into [select]: that keeps its loop tight, measurably. *)
let[@zero_alloc] [@inline never] score t c =
  let m = t.m and n = String.length c in
  if m = 0 then 1
  else if m > n || not (leftmost t c m n) then 0  (* [m > n]: skip the scan *)
  else if t.lo.(m - 1) = m - 1 then begin
    (* A prefix already earns every bonus. It needs no score matrix. *)
    if m > (max_int - prefix_bonus) / (per_char + bonus) then invalid_arg "Fuzzy.score: score too large";
    for i = 0 to m - 1 do t.pos.(i) <- i done;
    ((per_char + bonus) * m) + prefix_bonus
  end
  else begin
    if n > 46340 && m > Sys.max_array_length / n then invalid_arg "Fuzzy.score: matrix too large";
    rightmost t c;
    if m * n > Array.length t.dp then grow t (m * n);
    first_row t c;
    for i = 1 to m - 1 do next_row t c i done;
    trace t c
  end

let positions t = Array.copy t.pos

(* ---- Top k ----

   A heap of (score, length, index) triples with the worst kept match at
   the root, so a better match replaces it in O(log k). *)

(* Triple [a] ranks below (s, l, i): lower score, then longer, then later. *)
let[@inline] ranks_below (h : int array) a s l i =
  let a = 3 * a in
  h.(a) < s || (h.(a) = s && (h.(a + 1) > l || (h.(a + 1) = l && h.(a + 2) > i)))

let[@inline] worse (h : int array) a b =
  let b = 3 * b in
  ranks_below h a h.(b) h.(b + 1) h.(b + 2)

let[@inline] put (h : int array) a s l i =
  h.(3 * a) <- s;
  h.((3 * a) + 1) <- l;
  h.((3 * a) + 2) <- i

let[@inline] swap1 (h : int array) a b =
  let x = h.(a) in
  h.(a) <- h.(b);
  h.(b) <- x

let[@zero_alloc] swap h a b =
  let a = 3 * a and b = 3 * b in
  swap1 h a b;
  swap1 h (a + 1) (b + 1);
  swap1 h (a + 2) (b + 2)

let[@zero_alloc] rec sift_up (h : int array) i =
  let p = (i - 1) / 2 in
  if i > 0 && worse h i p then (swap h i p; sift_up h p)

let[@zero_alloc] rec sift_down (h : int array) n i =
  let l = (2 * i) + 1 in
  if l < n then begin
    let c = if l + 1 < n && worse h (l + 1) l then l + 1 else l in
    if worse h c i then (swap h c i; sift_down h n c)
  end

let[@zero_alloc] select t table k =
  let h = t.heap and n = ref 0 in
  for i = 0 to Array.length table - 1 do
    let c = Array.unsafe_get table i in  (* per candidate; [i] is in range *)
    let s = score t c in
    if s > 0 then begin
      let l = String.length c in
      if !n < k then (put h !n s l i; sift_up h !n; incr n)
      else if ranks_below h 0 s l i then (put h 0 s l i; sift_down h k 0)
    end
  done;
  !n

let top t ~k table =
  let k = Int.min k (Array.length table) in
  if k <= 0 then [||]
  else if k > Sys.max_array_length / 3 then invalid_arg "Fuzzy.top: heap too large"
  else begin
    if 3 * k > Array.length t.heap then t.heap <- Array.make (3 * k) 0;
    let n = select t table k in
    let out = Array.make n 0 in
    for r = n - 1 downto 0 do
      out.(r) <- t.heap.(2);
      swap t.heap 0 r;
      sift_down t.heap r 0
    done;
    out
  end
