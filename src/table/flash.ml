(* Per column, a time and a direction column, filled to [rows.(c)] rows
   (Column chunks start uninitialised, so new rows are set explicitly). *)

type t = { times : Column.t array; dirs : Column.t array; rows : int array }

let create n =
  let col _ = Column.create ~bits:10 () in
  { times = Array.init n col; dirs = Array.init n col; rows = Array.make n 0 }

let[@zero_alloc] extend t col row =
  let ct = Array.unsafe_get t.times col and cd = Array.unsafe_get t.dirs col in
  Column.reserve ct (row + 1);
  Column.reserve cd (row + 1);
  for i = Array.unsafe_get t.rows col to row do
    Column.set ct i Float.neg_infinity;
    Column.set cd i 0.
  done;
  Array.unsafe_set t.rows col (row + 1)

let[@zero_alloc] record t ~row ~col ~dir now =
  if row >= Array.unsafe_get t.rows col then extend t col row;
  Column.set (Array.unsafe_get t.times col) row (Float_u.to_float now);
  Column.set (Array.unsafe_get t.dirs col) row (Float.of_int (Int.compare dir 0))

let time t ~row ~col = if row < t.rows.(col) then Column.get t.times.(col) row else Float.neg_infinity
let dir t ~row ~col = if row < t.rows.(col) then Float.to_int (Column.get t.dirs.(col) row) else 0
