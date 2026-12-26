(* Ranges and the current row are held by entry, with the group epoch they
   were made in: a row entry always means the same row, a header only
   until the table regroups. *)

type range = { ea : int; eb : int; ca : int; cb : int; epoch : int }
type t = { mutable ranges : range list; mutable current : int; mutable cur_epoch : int }

let none = max_int
let create () = { ranges = []; current = none; cur_epoch = 0 }
let clear t = t.ranges <- []
let in_range dt i = i >= 0 && i < Datatable.rows dt
let pos dt epoch e = if e >= 0 || epoch = Datatable.group_epoch dt then Datatable.find dt e else -1

let add t dt a b ca cb =
  let r = { ea = Datatable.row dt a; eb = Datatable.row dt b; ca; cb; epoch = Datatable.group_epoch dt } in
  t.ranges <- r :: t.ranges

let select_rows t dt a b = if in_range dt a && in_range dt b then add t dt a b (-1) (-1)

let select_cells t dt l ~row_a ~col_a ~row_b ~col_b =
  let d = Layout.display l in
  let ok c = c >= 0 && c < Array.length d in
  if in_range dt row_a && in_range dt row_b && ok col_a && ok col_b then add t dt row_a row_b d.(col_a) d.(col_b)

let set_current t dt i =
  t.current <- (if in_range dt i then Datatable.row dt i else none);
  t.cur_epoch <- Datatable.group_epoch dt

let current t dt = if t.current = none then -1 else pos dt t.cur_epoch t.current

let span dt l r =
  let pa = pos dt r.epoch r.ea and pb = pos dt r.epoch r.eb in
  let width = Array.length (Layout.display l) in
  let qa, qb = if r.ca < 0 then (0, width - 1) else (Layout.shown l r.ca, Layout.shown l r.cb) in
  if pa < 0 || pb < 0 || qa < 0 || qb < 0 then None
  else Some (Int.min pa pb, Int.max pa pb, Int.min qa qb, Int.max qa qb)

let spans t dt l = List.filter_map (span dt l) t.ranges
let mem spans ~(row : int) ~(col : int) = List.exists (fun (a, b, c0, c1) -> row >= a && row <= b && col >= c0 && col <= c1) spans

let chosen t dt l =
  let sp = spans t dt l in
  let any f = List.exists f sp in
  let all = List.init (Datatable.rows dt) Fun.id and shown = Array.to_list (Layout.display l) in
  let rows = List.filter (fun i -> any (fun (a, b, _, _) -> i >= a && i <= b)) all in
  let cols = List.filteri (fun j _ -> any (fun (_, _, c0, c1) -> j >= c0 && j <= c1)) shown in
  (rows, Array.of_list cols)
