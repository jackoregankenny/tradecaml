(* [disp] and [pos] are derived from the rest and rebuilt on every change. *)

type t = {
  order_ : int array;
  widths : int array;
  pins : Schema.pin array;
  hide : bool array;
  mutable disp : int array;
  pos : int array;
}

let create cols =
  let n = Array.length cols in
  { order_ = Array.init n Fun.id; widths = Array.map (fun (c : Schema.column) -> c.width) cols;
    pins = Array.make n Schema.Unpinned; hide = Array.make n false; disp = Array.init n Fun.id;
    pos = Array.init n Fun.id }

let display t = Array.copy t.disp
let shown t c = t.pos.(c)
let order t = Array.copy t.order_
let width t c = t.widths.(c)
let pin t c = t.pins.(c)
let hidden t c = t.hide.(c)
let edge = function Schema.Left -> 0 | Unpinned -> 1 | Right -> 2

let rebuild t =
  let on e c = (not t.hide.(c)) && edge t.pins.(c) = e in
  let cols e = List.filter (on e) (Array.to_list t.order_) in
  t.disp <- Array.of_list (cols 0 @ cols 1 @ cols 2);
  Array.fill t.pos 0 (Array.length t.pos) (-1);
  Array.iteri (fun i c -> t.pos.(c) <- i) t.disp

let mem c l = List.exists (Int.equal c) l
let dedup l = List.rev (List.fold_left (fun seen c -> if mem c seen then seen else c :: seen) [] l)

let reorder t first =
  List.iter (fun c -> if c < 0 || c >= Array.length t.order_ then invalid_arg "Layout.reorder: column") first;
  let first = dedup first in
  let rest = List.filter (fun c -> not (mem c first)) (Array.to_list t.order_) in
  List.iteri (fun i c -> t.order_.(i) <- c) (first @ rest);
  rebuild t

let move t ~col ~to_ =
  let rest = List.filter (fun c -> c <> col) (Array.to_list t.order_) in
  let before = List.filteri (fun i _ -> i < to_) rest and after = List.filteri (fun i _ -> i >= to_) rest in
  reorder t (before @ (col :: after))

let set_width t ~col w = t.widths.(col) <- Int.max 0 w

let set_pin t ~col p =
  t.pins.(col) <- p;
  rebuild t

let set_hidden t ~col h =
  t.hide.(col) <- h;
  rebuild t
