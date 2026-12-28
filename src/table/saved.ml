(* ---- Escaping ---- *)

let escape s =
  let b = Buffer.create (String.length s) in
  let put = function '\\' -> "\\\\" | '\t' -> "\\t" | '\n' -> "\\n" | '\r' -> "\\r" | c -> String.make 1 c in
  String.iter (fun c -> Buffer.add_string b (put c)) s;
  Buffer.contents b

let unescape s =
  let b = Buffer.create (String.length s) and i = ref 0 in
  let code = function 't' -> '\t' | 'n' -> '\n' | 'r' -> '\r' | c -> c in
  while !i < String.length s do
    if s.[!i] = '\\' && !i + 1 < String.length s then (incr i; Buffer.add_char b (code s.[!i]))
    else Buffer.add_char b s.[!i];
    incr i
  done;
  Buffer.contents b

(* ---- Writing ---- *)

let pin_word = function Schema.Unpinned -> "-" | Left -> "left" | Right -> "right"
let nums a = List.map Scale.Text.exact (Array.to_list a)

let agg_name = function
  | Schema.Sum -> "sum"
  | Mean -> "mean"
  | Min -> "min"
  | Max -> "max"
  | Count -> "count"
  | Last -> "last"
  | Wmean _ -> "wmean"

let agg_words name a = agg_name a :: (match a with Wmean w -> [ name w ] | _ -> [])

let pred_words = function
  | Schema.Eq x -> [ "eq"; Scale.Text.exact x ]
  | Lt x -> [ "lt"; Scale.Text.exact x ]
  | Gt x -> [ "gt"; Scale.Text.exact x ]
  | Between (x, y) -> [ "between"; Scale.Text.exact x; Scale.Text.exact y ]
  | One_of a -> "oneof" :: nums a
  | Is s -> [ "is"; s ]
  | Any_of a -> "anyof" :: Array.to_list a
  | Contains s -> [ "contains"; s ]

let assigned a = List.filter_map (fun c -> Option.map (fun x -> (c, x)) a.(c)) (List.init (Array.length a) Fun.id)

let line fs = String.concat "\t" (List.map escape fs) ^ "\n"
let dir_word = function Schema.Asc -> "asc" | Desc -> "desc"

let column_line name l c =
  let shown = if Layout.hidden l c then "hidden" else "shown" in
  line [ "column"; name c; string_of_int (Layout.width l c); pin_word (Layout.pin l c); shown ]

let save ?layout dt =
  let cols = Datatable.columns dt and v = Datatable.view dt in
  let name c = cols.(c).Schema.name in
  let columns l = List.map (column_line name l) (Array.to_list (Layout.order l)) in
  String.concat ""
    ((line [ "view"; "1" ] :: Option.fold ~none:[] ~some:columns layout)
    @ (if String.equal v.search "" then [] else [ line [ "search"; v.search ] ])
    @ List.map (fun (c, d) -> line [ "sort"; name c; dir_word d ]) v.sort
    @ List.map (fun c -> line [ "group"; name c ]) v.groups
    @ List.map (fun (c, a) -> line ("agg" :: name c :: agg_words name a)) (assigned v.aggs)
    @ List.map (fun (c, p) -> line ("filter" :: name c :: pred_words p)) (assigned v.filters))

(* ---- Reading ---- *)

let num = float_of_string_opt

let num_list l =
  let xs = List.filter_map num l in
  if List.length xs = List.length l then Some (Array.of_list xs) else None

let pred_of = function
  | [ "eq"; x ] -> Option.map (fun x -> Schema.Eq x) (num x)
  | [ "lt"; x ] -> Option.map (fun x -> Schema.Lt x) (num x)
  | [ "gt"; x ] -> Option.map (fun x -> Schema.Gt x) (num x)
  | [ "between"; x; y ] -> Option.bind (num x) (fun x -> Option.map (fun y -> Schema.Between (x, y)) (num y))
  | "oneof" :: l -> Option.map (fun a -> Schema.One_of a) (num_list l)
  | [ "is"; s ] -> Some (Schema.Is s)
  | "anyof" :: l -> Some (Schema.Any_of (Array.of_list l))
  | [ "contains"; s ] -> Some (Schema.Contains s)
  | _ -> None

let agg_of col = function
  | "wmean" :: w :: _ -> Option.map (fun w -> Schema.Wmean w) (col w)
  | word :: _ -> List.find_opt (fun a -> String.equal (agg_name a) word) Schema.[ Sum; Mean; Min; Max; Count; Last ]
  | [] -> None

let pin_of = function "left" -> Schema.Left | "right" -> Right | _ -> Unpinned

let column_of c = function
  | w :: p :: h :: _ -> Option.map (fun w -> (c, Int.max 0 w, pin_of p, String.equal h "hidden")) (int_of_string_opt w)
  | _ -> None

type parsed = {
  columns : (int * int * Schema.pin * bool) list;
  search : string;
  sort : (int * Schema.dir) list;
  groups : int list;
  aggs : (int * Schema.agg) list;
  filters : (int * Schema.pred) list;
}

let empty () = { columns = []; search = ""; sort = []; groups = []; aggs = []; filters = [] }

let dir_of = function "asc" -> Some Schema.Asc | "desc" -> Some Schema.Desc | _ -> None
let with_column v c words = Option.map (fun x -> { v with columns = x :: v.columns }) (column_of c words)
let with_sort v c word = Option.map (fun d -> { v with sort = (c, d) :: v.sort }) (dir_of word)

let with_agg cols col v c words =
  match agg_of col words with
  | Some a when Schema.agg_fits cols c a -> Some { v with aggs = (c, a) :: v.aggs }
  | _ -> None

let with_filter cols v c words =
  match pred_of words with
  | Some p when Schema.pred_fits cols.(c) p -> Some { v with filters = (c, p) :: v.filters }
  | _ -> None

(* Fold one line into the view (lists built in reverse). A line naming no
   known column, or one that doesn't parse or fit, leaves [v] as it was. *)
let read cols col v fields =
  let on n f = match col n with Some c -> Option.value ~default:v (f c) | None -> v in
  match fields with
  | "column" :: n :: words -> on n (fun c -> with_column v c words)
  | "sort" :: n :: d :: _ -> on n (fun c -> with_sort v c d)
  | "search" :: q :: _ -> { v with search = q }
  | "group" :: n :: _ -> on n (fun c -> Some { v with groups = c :: v.groups })
  | "agg" :: n :: words -> on n (fun c -> with_agg cols col v c words)
  | "filter" :: n :: words -> on n (fun c -> with_filter cols v c words)
  | _ -> v

let parse cols s =
  let col n = Seq.find (fun c -> String.equal cols.(c).Schema.name n) (Seq.init (Array.length cols) Fun.id) in
  let lines = List.map (fun l -> List.map unescape (String.split_on_char '\t' l)) (String.split_on_char '\n' s) in
  match lines with
  | [ "view"; "1" ] :: rest -> List.fold_left (read cols col) (empty ()) rest
  | _ -> invalid_arg "Saved.restore: not a version 1 view"

let apply_layout l columns =
  let apply (c, w, p, h) =
    Layout.set_width l ~col:c w;
    Layout.set_pin l ~col:c p;
    Layout.set_hidden l ~col:c h
  in
  List.iter apply columns;
  Layout.reorder l (List.map (fun (c, _, _, _) -> c) columns)

let restore ?layout dt s =
  let cols = Datatable.columns dt in
  let p = parse cols s in
  let assoc l (c : int) = List.find_map (fun (k, x) -> if k = c then Some x else None) l in
  Option.iter (fun l -> apply_layout l (List.rev p.columns)) layout;
  Datatable.set_view dt
    { filters = Array.init (Array.length cols) (assoc p.filters); search = p.search; sort = List.rev p.sort;
      groups = List.rev p.groups; aggs = Array.init (Array.length cols) (assoc p.aggs) }

let exact = Scale.Text.exact
