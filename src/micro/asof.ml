open Pure

(* [last] is a hint, rechecked even when the column has changed. Search
   for the first time strictly after the query in [lo, hi), with [hi]
   itself a possible answer (including the sentinel n). *)

type t = { mutable last : int }

let create () = { last = -1 }

let[@zero_alloc] upper times lo hi query =
  let q = Float_u.to_float query and lo = ref lo and hi = ref hi in
  while !lo < !hi do
    let mid = !lo + ((!hi - !lo) lsr 1) in
    if Float.(Column.get times mid <= q) then lo := mid + 1 else hi := mid
  done;
  !lo

(* Double the range until it brackets the answer. Cap the step before
   adding so even a column of max_int rows is safe. *)
let[@zero_alloc] forward times n start query =
  let q = Float_u.to_float query and lo = ref start and i = ref start and step = ref 1 in
  while !i < n && Float.(Column.get times !i <= q) do
    lo := !i + 1;
    i := !i + Int.min !step (n - !i);
    step := if !step > max_int / 2 then max_int else 2 * !step
  done;
  upper times !lo !i query

let[@zero_alloc] find t times ~n query =
  if n < 0 then invalid_arg "Asof.find: negative length";
  let q = Float_u.to_float query and i = t.last in
  if Float.is_nan q then -1
  else begin
    let next =
      if i >= n then upper times 0 n query
      else if i >= 0 && Float.(Column.get times i > q) then upper times 0 i query
      else forward times n (i + 1) query
    in
    t.last <- next - 1;
    t.last
  end

(* Keep the inner scan separate. With a nested while, the arm64 backend
   materialises the comparison as a boolean on every probe. This tail loop
   branches directly on it and passes the query unboxed. *)
let[@zero_alloc] rec advance times n i query =
  if i < n && Float.(Column.get times i <= Float_u.to_float query) then advance times n (i + 1) query else i

let[@zero_alloc] join times ~n ~queries ~m ~dst =
  if n < 0 || m < 0 || m > Array.length dst then invalid_arg "Asof.join: invalid lengths";
  let i = ref 0 in
  for j = 0 to m - 1 do
    let q = Column.get queries j in
    i := advance times n !i (Float_u.of_float q);
    dst.(j) <- if Float.is_nan q then -1 else !i - 1
  done
