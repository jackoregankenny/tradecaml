(* Datatable against a naive reference: filter a list, stable-sort it, group
   it. Random sequences of appends, edits, filter, search, sort, grouping,
   aggregate and collapse changes must give the same visible rows, group
   headers and aggregates after every step, and every entry whose text
   changed must have a new version. Then random saved views and exact
   floats, and fixed tests for export, selection, following the tail and
   the review's regressions. *)
open Colstore
open Table
module D = Datatable

(* Schema: 0 sym (text), 1 px (price), 2 qty (number), 3 chg (change), 4 book (text). *)
let cols =
  Schema.
    [| column "sym" Text (Str 0); column "px" (Price { tick = 0.25 }) (Num 0);
       column "qty" (Number { decimals = 0 }) (Num 1); column "chg" (Change { decimals = 1 }) (Num 2);
       column "book" Text (Str 1) |]

let syms = [| "AA"; "AB"; "BA"; "bb"; "" |]
let books = [| "x"; "y"; "z" |]
let pxs = [| Float.nan; 0.; 0.25; 0.5; 1.; 1.25; 2.; 3.5; 1e16; -1e16; Float.infinity; Float.neg_infinity |]

type op =
  | Append of int * int * int * int * int (* sym px qty chg book *)
  | Edit of int * int * int * bool (* row (mod n), column, value index, through the table *)
  | Filter of int * Schema.pred option
  | Search of string
  | Sort of (int * Schema.dir) list
  | Group of int list
  | Agg of int * Schema.agg option
  | Collapse of int * bool (* visible header (mod headers) *)
  | Scroll of int * int
  | Follow of bool
  | Select of int * int
  | Clear
  | Save
  | Restore
  | Refresh

let num_value col k = match col with 1 -> pxs.(k mod Array.length pxs) | 2 -> Float.of_int (1 + (k mod 5)) | _ -> Float.of_int ((k mod 4) - 1) |> fun v -> if v > 1. then Float.nan else v

let text_value col k = if col = 0 then syms.(k mod Array.length syms) else books.(k mod Array.length books)

let gen_op =
  let open QCheck.Gen in
  let small = int_range 0 20 in
  let dir = map (fun b -> if b then Schema.Asc else Schema.Desc) bool in
  let pred_for c =
    if c = 0 || c = 4 then
      oneof
        [ map (fun k -> Schema.Is (text_value c k)) small;
          map2 (fun a b -> Schema.Any_of [| text_value c a; text_value c b |]) small small;
          map (fun k -> Schema.Contains [| "a"; "B"; "x"; "" |].(k mod 4)) small ]
    else
      oneof
        [ map (fun k -> Schema.Eq (num_value c k)) small; map (fun k -> Schema.Lt (num_value c k)) small;
          map (fun k -> Schema.Gt (num_value c k)) small;
          map2 (fun a b -> Schema.Between (num_value c a, num_value c b)) small small;
          map2 (fun a b -> Schema.One_of [| num_value c a; num_value c b |]) small small ]
  in
  oneof_weighted
    [ (12, map (fun (a, b, c, d, e) -> Append (a, b, c, d, e)) (tup5 small small small small small));
      (6, map (fun (r, c, v, th) -> Edit (r, c, v, th)) (tup4 (int_range 0 10_000) (int_range 0 4) small bool));
      (2, int_range 0 4 >>= fun c -> map (fun p -> Filter (c, p)) (option (pred_for c)));
      (1, map (fun k -> Search [| ""; "a"; "b x"; "A"; "zz" |].(k mod 5)) small);
      (1, map (fun l -> Sort l) (list_size (int_range 0 3) (pair (int_range 0 4) dir)));
      (1, map (fun l -> Group (List.sort_uniq compare l)) (list_size (int_range 0 2) (oneof_list [ 0; 4; 2 ])));
      ( 1,
        map2
          (fun c a ->
            let a = if c = 0 || c = 4 then (match a with Some (Schema.Count | Schema.Last) -> a | _ -> Some Schema.Count) else a in
            Agg (c, a))
          (int_range 0 4)
          (option (oneof_list Schema.[ Sum; Mean; Wmean 2; Wmean 3; Min; Max; Count; Last ])) );
      (2, map2 (fun k b -> Collapse (k, b)) (int_range 0 1000) bool);
      (2, map2 (fun a b -> Scroll (a, b)) small small);
      (1, map (fun b -> Follow b) bool);
      (2, map2 (fun a b -> Select (a, b)) small small);
      (1, return Clear); (1, return Save); (1, return Restore);
      (1, return Refresh) ]

let show_op = function
  | Append (a, b, c, d, e) -> Printf.sprintf "append %d %d %d %d %d" a b c d e
  | Edit (r, c, v, th) -> Printf.sprintf "edit %d col %d %d%s" r c v (if th then " (table)" else "")
  | Filter (c, None) -> Printf.sprintf "filter %d none" c
  | Filter (c, Some _) -> Printf.sprintf "filter %d some" c
  | Search s -> Printf.sprintf "search %S" s
  | Sort l -> "sort " ^ String.concat "," (List.map (fun (c, d) -> string_of_int c ^ if d = Schema.Asc then "a" else "d") l)
  | Group l -> "group " ^ String.concat "," (List.map string_of_int l)
  | Agg (c, _) -> Printf.sprintf "agg %d" c
  | Collapse (k, b) -> Printf.sprintf "collapse %d %b" k b
  | Scroll (a, b) -> Printf.sprintf "scroll %d %d" a b
  | Follow b -> Printf.sprintf "follow %b" b
  | Select (a, b) -> Printf.sprintf "select %d %d" a b
  | Clear -> "clear"
  | Save -> "save"
  | Restore -> "restore"
  | Refresh -> "refresh"

(* ---- The reference ---- *)

type model = {
  src : Source.t;
  newest : bool;
  filters : Schema.pred option array;
  mutable search : string list;
  mutable sort : (int * Schema.dir) list;
  mutable group : int list;
  aggs : Schema.agg option array;
  mutable collapsed : string list list; (* key paths *)
}

let value m c r = match cols.(c).field with Schema.Num f -> `N (Source.num m.src f r) | Schema.Str f -> `S (Source.text m.src f r)

let lower = String.lowercase_ascii

let contains s n =
  let s = lower s and n = lower n in
  let ls = String.length s and ln = String.length n in
  let rec go i = i + ln <= ls && (String.sub s i ln = n || go (i + 1)) in
  ln = 0 || go 0

let passes m r =
  let ok c =
    match (m.filters.(c), value m c r) with
    | None, _ -> true
    | Some (Schema.Eq x), `N v -> v = x
    | Some (Schema.Lt x), `N v -> v < x
    | Some (Schema.Gt x), `N v -> v > x
    | Some (Schema.Between (a, b)), `N v -> a <= v && v <= b
    | Some (Schema.One_of a), `N v -> Array.exists (fun x -> x = v) a
    | Some (Schema.Is x), `S s -> s = x
    | Some (Schema.Any_of a), `S s -> Array.mem s a
    | Some (Schema.Contains n), `S s -> contains s n
    | _ -> false
  in
  List.for_all ok [ 0; 1; 2; 3; 4 ]
  && List.for_all (fun w -> contains (Source.text m.src 0 r) w || contains (Source.text m.src 1 r) w) m.search

let d_of = function Schema.Asc -> 1 | Schema.Desc -> -1

let cmp_val d a b =
  match (a, b) with
  | `N x, `N y ->
      if Float.is_nan x || Float.is_nan y then compare (Float.is_nan x) (Float.is_nan y) else d * compare x y
  | `S x, `S y -> if x = "" || y = "" then compare (x = "") (y = "") else d * compare x y
  | _ -> assert false

let level_dir m c = match List.assoc_opt c m.sort with Some d -> d_of d | None -> 1

let row_cmp m a b =
  let rec go = function
    | [] -> if m.newest then compare b a else compare a b
    | (c, d) :: rest ->
        let x = cmp_val (d_of d) (value m c a) (value m c b) in
        if x <> 0 then x else go rest
  in
  go m.sort

(* Group keys as the table shows them; the grouped numeric column (qty)
   holds small integers, so equal text means equal key. *)
let key_repr = function `N x -> Schema.format ~plain:false (Number { decimals = 0 }) x | `S s -> s

type entry = R of int | H of string list

(* Visible entries in order. *)
let reference m =
  let n = Source.length m.src in
  let all = List.init n Fun.id in
  let rec build levels path rows =
    match levels with
    | [] -> List.map (fun r -> R r) (List.stable_sort (row_cmp m) (List.filter (passes m) rows))
    | c :: rest ->
        let d = level_dir m c in
        let keys = List.sort_uniq (fun a b -> if key_repr a = key_repr b then 0 else let x = cmp_val d a b in if x = 0 then compare (key_repr a) (key_repr b) else x) (List.map (fun r -> value m c r) rows) in
        List.concat_map
          (fun k ->
            let members = List.filter (fun r -> key_repr (value m c r) = key_repr k) rows in
            let p = path @ [ key_repr k ] in
            if List.exists (passes m) members then
              H p :: (if List.mem p m.collapsed then [] else build rest p members)
            else [])
          keys
  in
  build m.group [] all

let group_path t g =
  let rec go g acc =
    assert (D.group_level t g = (if g = 0 then 0 else 1 + D.group_level t (D.group_parent t g)));
    if g <= 0 then acc
    else
      let k = D.group_key t g in
      go (D.group_parent t g) (k :: acc)
  in
  go g []

let actual t = List.init (D.rows t) (fun i -> let e = D.row t i in if e >= 0 then R e else H (group_path t (-1 - e)))

(* Rows of a group by key path ([] for the totals), passing the filters. *)
let members m path =
  List.filter
    (fun r ->
      passes m r
      && List.for_all2 (fun c k -> key_repr (value m c r) = k) (List.filteri (fun i _ -> i < List.length path) m.group) path)
    (List.init (Source.length m.src) Fun.id)

(* Exact for these values: infinities, multiples of 1e16 and small
   multiples of 1/4 (summed apart, then one rounding). *)
let exact_sum xs =
  let has v = List.exists (fun x -> x = v) xs in
  if List.exists Float.is_nan xs || (has Float.infinity && has Float.neg_infinity) then Float.nan
  else if has Float.infinity then Float.infinity
  else if has Float.neg_infinity then Float.neg_infinity
  else
    let big, small = List.partition (fun x -> Float.abs x >= 1e15) xs in
    List.fold_left ( +. ) 0. big +. List.fold_left ( +. ) 0. small

let expected_agg m rows c a =
  let num r c = match cols.(c).field with Schema.Num f -> Source.num m.src f r | Schema.Str _ -> Float.nan in
  let vs = List.filter (fun v -> not (Float.is_nan v)) (List.map (fun r -> num r c) rows) in
  let nvs = List.length vs in
  match a with
  | Schema.Count -> Float.of_int (List.length rows)
  | Schema.Sum -> exact_sum vs
  | Schema.Mean -> if nvs = 0 then Float.nan else exact_sum vs /. Float.of_int nvs
  | Schema.Min -> if nvs = 0 then Float.nan else List.fold_left Float.min Float.infinity vs
  | Schema.Max -> if nvs = 0 then Float.nan else List.fold_left Float.max Float.neg_infinity vs
  | Schema.Last -> if rows = [] then Float.nan else num (List.fold_left max (-1) rows) c
  | Schema.Wmean w ->
      let ws = List.filter (fun (v, w) -> not (Float.is_nan v || Float.is_nan w)) (List.map (fun r -> (num r c, num r w)) rows) in
      let sw = exact_sum (List.map snd ws) in
      if ws = [] || sw = 0. then Float.nan else exact_sum (List.map (fun (v, w) -> v *. w) ws) /. sw

let close a b =
  a = b || (Float.is_nan a && Float.is_nan b)
  || (Float.is_finite a && Float.is_finite b && Float.abs (a -. b) <= 1e-6 *. Float.max 1. (Float.abs b))

let agg_name = function
  | Schema.Sum -> "sum" | Mean -> "mean" | Wmean _ -> "wmean" | Min -> "min" | Max -> "max" | Count -> "count" | Last -> "last"

let aggs_agree t m =
  let check g path =
    List.for_all
      (fun c ->
        match m.aggs.(c) with
        | None -> true
        | Some a ->
            let got = D.agg_value t ~group:g ~col:c and want = expected_agg m (members m path) c a in
            close got want
            || QCheck.Test.fail_reportf "agg %s col %d group [%s]: got %h want %h" (agg_name a) c (String.concat "/" path) got want)
      [ 0; 1; 2; 3; 4 ]
  in
  check 0 []
  && List.for_all
       (fun i ->
         let e = D.row t i in
         e >= 0 || check (-1 - e) (group_path t (-1 - e)))
       (List.init (D.rows t) Fun.id)

let show_entries l =
  String.concat " " (List.map (function R r -> string_of_int r | H p -> "[" ^ String.concat "/" p ^ "]") l)

(* The repaint contract, on the current screen: an entry
   whose text changed since the last step has a new version. [window] must
   agree with [row]. *)
let repaint t seen top height =
  let buf = Array.make height 0 in
  let n = D.window t ~top buf in
  let texts e = String.concat "|" (List.init 5 (D.cell_text t e)) in
  let ok e =
    let v = D.version_of t e and s = texts e in
    let fine = match Hashtbl.find_opt seen e with Some (v0, s0) -> v <> v0 || String.equal s s0 | None -> true in
    Hashtbl.replace seen e (v, s);
    fine || QCheck.Test.fail_reportf "entry %d: text changed, version did not" e
  in
  (n = Int.min height (D.rows t - top) || QCheck.Test.fail_reportf "window: %d of %d" n (D.rows t))
  && List.for_all (fun i -> buf.(i) = D.row t (top + i)) (List.init n Fun.id)
  && ok (-1) && List.for_all ok (List.init (D.rows t) (D.row t))
  && (match D.row t (D.rows t) with _ -> false | exception Invalid_argument _ -> true)

let random_streams =
  let count = match Sys.getenv_opt "TABLE_SMALL" with Some _ -> 30 | None -> 300 in
  QCheck.Test.make ~count ~name:"table: random streams match filter-sort-group of a list"
    QCheck.(make ~print:(fun (newest, block, ops) ->
        Printf.sprintf "newest=%b block=%d: %s" newest block (String.concat "; " (List.map show_op ops)))
      Gen.(triple bool (oneof_list [ 4; 5; 64 ]) (list_size (int_range 1 300) gen_op)))
    (fun (newest, block, ops) ->
      let src = Source.log ~nums:3 ~texts:2 () in
      let t = D.create ~order:(if newest then D.Newest_first else D.Oldest_first) ~block cols src in
      let seen = Hashtbl.create 64 in
      let m = { src = Source.log ~nums:3 ~texts:2 (); newest; filters = Array.make 5 None; search = []; sort = []; group = []; aggs = Array.make 5 None; collapsed = [] } in
      let selection = Selection.create () and layout = Layout.create cols in
      let ranges = ref [] and current = ref None and epoch = ref 0 in
      let top = ref 0 and height = ref 30 and follow = ref false and visible = ref [] in
      D.set_viewport t ~top:0 ~height:!height;
      let snapshot () =
        (Saved.save t, Array.copy m.filters, m.search, m.sort, m.group, Array.copy m.aggs)
      in
      let saved = ref (snapshot ()) in
      let regroup () = incr epoch; m.collapsed <- [] in
      let step op =
        match op with
        | Append (a, b, c, d, e) ->
            let append src =
              let r = Source.add_row src in
              Source.set_text src ~row:r ~field:0 (text_value 0 a);
              Source.set_num src ~row:r ~field:0 (num_value 1 b);
              Source.set_num src ~row:r ~field:1 (num_value 2 c);
              Source.set_num src ~row:r ~field:2 (num_value 3 d);
              Source.set_text src ~row:r ~field:1 (text_value 4 e)
            in
            append m.src; append src;
            D.appended t
        | Edit (r, c, v, through) ->
            let n = Source.length src in
            if n > 0 then begin
              let r = r mod n in
              match cols.(c).field with
              | Schema.Num f ->
                  Source.set_num m.src ~row:r ~field:f (num_value c v);
                  if through then D.set_num t ~row:r ~col:c (Float_u.of_float (num_value c v))
                  else (Source.set_num src ~row:r ~field:f (num_value c v); D.changed t r)
              | Schema.Str f ->
                  Source.set_text m.src ~row:r ~field:f (text_value c v);
                  if through then D.set_text t ~row:r ~col:c (text_value c v)
                  else (Source.set_text src ~row:r ~field:f (text_value c v); D.changed t r)
            end
        | Filter (c, p) -> m.filters.(c) <- p; D.set_filter t ~col:c p
        | Search s ->
            m.search <- List.filter (( <> ) "") (String.split_on_char ' ' s);
            D.set_search t s
        | Sort l ->
            (* The table drops nothing; the reference uses the first key per column. *)
            m.sort <- l;
            D.set_sort t l
        | Group l -> m.group <- l; regroup (); D.set_group t l
        | Agg (c, a) -> m.aggs.(c) <- a; D.set_agg t ~col:c a
        | Collapse (k, b) ->
            let heads = List.filter (fun i -> D.row t i < 0) (List.init (D.rows t) Fun.id) in
            if heads <> [] then begin
              let i = List.nth heads (k mod List.length heads) in
              let g = -1 - D.row t i in
              let p = group_path t g in
              m.collapsed <- List.filter (( <> ) p) m.collapsed @ if b then [ p ] else [];
              D.set_collapsed t g b;
              assert (D.collapsed t g = b)
            end
        | Scroll (i, h) ->
            height := h; top := i; follow := false;
            D.set_viewport t ~top:i ~height:h
        | Follow b -> follow := b; D.set_follow t b
        | Select (a, b) ->
            let n = List.length !visible in
            if n > 0 then begin
              let a = a mod n and b = b mod n in
              let at i = (!epoch, List.nth !visible i) in
              current := Some (at a);
              ranges := (at a, at b) :: !ranges;
              Selection.set_current selection t a;
              Selection.select_rows selection t a b
            end
        | Clear -> ranges := []; Selection.clear selection
        | Save -> saved := snapshot ()
        | Restore ->
            let text, filters, search, sort, group, aggs = !saved in
            Array.blit filters 0 m.filters 0 5;
            Array.blit aggs 0 m.aggs 0 5;
            m.search <- search; m.sort <- sort; m.group <- group;
            regroup (); Saved.restore t text
        | Refresh -> regroup (); D.refresh t
      in
      let screen op want =
        let n = List.length want in
        let position e = Option.value ~default:(-1) (List.find_index (( = ) e) want) in
        let selected (since, e) = match e with H _ when since <> !epoch -> -1 | _ -> position e in
        let span (a, b) =
          let a = selected a and b = selected b in
          if a < 0 || b < 0 then None else Some (Int.min a b, Int.max a b, 0, 4)
        in
        let clamp i = Int.max 0 (Int.min (n - 1) i) in
        top := (if !follow then (if newest then 0 else Int.max 0 (n - !height))
                else match op, List.nth_opt !visible !top with
                | (Append _ | Edit _ | Collapse _), Some e when !top > 0 && position e >= 0 -> position e
                | Collapse _, Some _ ->
                    (* A collapse removes a contiguous run. The first
                       surviving entry after the screen moves up to it. *)
                    let after = List.filteri (fun i _ -> i >= !top) !visible in
                    (match List.find_opt (fun e -> position e >= 0) after with
                     | Some e -> position e
                     | None -> clamp !top)
                | _ -> clamp !top);
        visible := want;
        let v = D.view t in
        let spans = List.filter_map span !ranges in
        let rows, columns = Selection.chosen selection t layout in
        let chosen i = List.exists (fun (lo, hi, _, _) -> lo <= i && i <= hi) spans in
        (D.top t = !top || QCheck.Test.fail_reportf "after %s: top %d want %d" (show_op op) (D.top t) !top)
        && Selection.current selection t = Option.fold ~none:(-1) ~some:selected !current
        && Selection.spans selection t layout = spans
        && rows = List.filter chosen (List.init n Fun.id)
        && columns = (if spans = [] then [||] else [| 0; 1; 2; 3; 4 |])
        && v.sort = m.sort && v.groups = m.group && v.aggs = m.aggs
        && v.search = String.concat " " m.search && compare v.filters m.filters = 0
        && List.for_all (fun r -> D.find t r = position (R r)) (List.init (Source.length m.src) Fun.id)
        && repaint t seen !top !height
        && List.for_all
             (function
               | H path ->
                   let g = -1 - D.row t (position (H path)) in
                   D.collapsed t g = List.mem path m.collapsed
               | R r ->
                   List.for_all
                     (fun c ->
                       match value m c r with
                       | `N x -> D.cell_text t r c = Schema.format ~plain:false cols.(c).kind x
                       | `S s -> D.cell_text t r c = s)
                     [ 0; 1; 2; 3; 4 ])
             want
      in
      List.for_all
        (fun op ->
          step op;
          let want = reference m and got = actual t in
          (got = want
          || QCheck.Test.fail_reportf "after %s:\n got  %s\n want %s" (show_op op) (show_entries got) (show_entries want))
          && aggs_agree t m
          && List.for_all (fun i -> D.find t (D.row t i) = i) (List.init (D.rows t) Fun.id)
          && D.group_epoch t = !epoch
          && screen op want)
        ops)

(* ---- Fixed tests ---- *)

let fail fmt = Printf.ksprintf failwith fmt
let check name b = if not b then fail "%s" name

let small () =
  let px = Column.create () and qty = Column.create () in
  Column.reserve px 4;
  Column.reserve qty 4;
  List.iteri (fun i v -> Column.set px i v) [ 101.5; 99.25; 1234.75; Float.nan ];
  List.iteri (fun i v -> Column.set qty i v) [ 10.; 20.; 5.; 1. ];
  let src = Source.of_columns ~nums:[| px; qty |] ~texts:[| [| "AAPL"; "MSFT, Inc"; "TSLA"; "q\"x" |] |] ~length:4 in
  D.create
    Schema.[| column "sym" Text (Str 0); column "px" (Price { tick = 0.25 }) (Num 0); column "qty" (Number { decimals = 0 }) (Num 1) |]
    src


let all_cols t = Array.init (Array.length (D.columns t)) Fun.id

(* ---- Saved views and exact floats ---- *)

let exact_floats =
  QCheck.Test.make ~count:20_000 ~name:"saved: floats read back bit for bit" QCheck.int64 (fun bits ->
      let x = Int64.float_of_bits bits in
      let y = float_of_string (Saved.exact x) in
      (Float.is_nan x && Float.is_nan y) || Int64.equal (Int64.bits_of_float y) bits
      || QCheck.Test.fail_reportf "%h wrote %s" x (Saved.exact x))

let gen_view =
  let open QCheck.Gen in
  let pred c = if c = 0 || c = 4 then map (fun s -> Schema.Contains s) (oneof_list [ "a"; "tab\there"; "x\\y" ])
    else map (fun k -> Schema.Lt (pxs.(k mod Array.length pxs) +. 0.1)) (int_range 0 20) in
  let agg c = if c = 0 || c = 4 then oneof_list [ Schema.Count; Last ] else oneof_list Schema.[ Sum; Wmean 2; Max ] in
  let per f = flatten_array (Array.init 5 (fun c -> option (f c))) in
  map (fun ((filters, aggs, search), (sort, groups, moves)) -> (filters, aggs, search, sort, groups, moves))
    (pair
       (triple (per pred) (per agg) (oneof_list [ ""; "a b"; "x" ]))
       (triple
          (list_size (int_range 0 3) (pair (int_range 0 4) (oneof_list Schema.[ Asc; Desc ])))
          (list_size (int_range 0 2) (oneof_list [ 0; 4; 2 ]))
          (list_size (int_range 0 4) (triple (int_range 0 4) (int_range 0 4) (int_range 1 30)))))

let random_views =
  QCheck.Test.make ~count:300 ~name:"saved: random views round-trip" (QCheck.make gen_view)
    (fun (filters, aggs, search, sort, groups, moves) ->
      let make () =
        let src = Source.log ~nums:3 ~texts:2 () in
        for i = 0 to 9 do
          let r = Source.add_row src in
          Source.set_num src ~row:r ~field:0 (Float.of_int i);
          Source.set_text src ~row:r ~field:0 syms.(i mod 5)
        done;
        let t = D.create cols src in
        (t, Layout.create cols)
      in
      let t, l = make () in
      List.iter (fun (c, to_, w) -> Layout.move l ~col:c ~to_; Layout.set_width l ~col:c w; Layout.set_hidden l ~col:c (w > 20)) moves;
      D.set_view t { filters; aggs; search; sort; groups = List.sort_uniq compare groups };
      let s = Saved.save ~layout:l t in
      let u, m = make () in
      Saved.restore ~layout:m u s;
      String.equal (Saved.save ~layout:m u) s
      && List.init (D.rows t) (D.row t) = List.init (D.rows u) (D.row u)
      || QCheck.Test.fail_reportf "view:\n%s\nback:\n%s" s (Saved.save ~layout:m u))

(* ---- Fixed tests ---- *)

let fail fmt = Printf.ksprintf failwith fmt
let check name b = if not b then fail "%s" name
let raises f = match f () with _ -> false | exception Invalid_argument _ -> true

let small () =
  let px = Column.create () and qty = Column.create () in
  Column.reserve px 4;
  Column.reserve qty 4;
  List.iteri (fun i v -> Column.set px i v) [ 101.5; 99.25; 1234.75; Float.nan ];
  List.iteri (fun i v -> Column.set qty i v) [ 10.; 20.; 5.; 1. ];
  let src = Source.of_columns ~nums:[| px; qty |] ~texts:[| [| "AAPL"; "MSFT, Inc"; "TSLA"; "q\"x" |] |] ~length:4 in
  D.create
    Schema.[| column "sym" Text (Str 0); column "px" (Price { tick = 0.25 }) (Num 0); column "qty" (Number { decimals = 0 }) (Num 1) |]
    src

let saved_view () =
  let cols = Schema.[| column "a\tb\nc\rd\\e" Text (Str 0) |] in
  let t = D.create cols (Source.log ~nums:0 ~texts:1 ()) in
  D.set_filter t ~col:0 (Some (Any_of [| ""; "\t"; "\n"; "\\n" |]));
  D.set_sort t [ (0, Desc) ];
  let saved = Saved.save t in
  Saved.restore t (saved ^ "sort\tmissing\tasc\nfilter\tmissing\teq\tx\n");
  check "escaped column and values" (Saved.save t = saved);
  let t = small () in
  let l = Layout.create (D.columns t) in
  Layout.move l ~col:2 ~to_:0;
  Layout.set_width l ~col:1 17;
  Layout.set_pin l ~col:0 Schema.Left;
  Layout.set_hidden l ~col:2 true;
  D.set_filter t ~col:1 (Some (Schema.Between (0.1, 1e300)));
  D.set_filter t ~col:0 (Some (Schema.Any_of [| "AAPL"; "tab\there"; "MSFT, Inc" |]));
  D.set_search t "a";
  D.set_sort t [ (2, Schema.Desc); (0, Schema.Asc) ];
  D.set_group t [ 0 ];
  D.set_agg t ~col:2 (Some (Schema.Wmean 1));
  let s = Saved.save ~layout:l t in
  let u = small () and m = Layout.create (D.columns t) in
  Saved.restore ~layout:m u s;
  check "round trip: same text" (String.equal (Saved.save ~layout:m u) s);
  check "round trip: same rows" (List.init (D.rows t) (D.row t) = List.init (D.rows u) (D.row u));
  check "round trip: display" (Layout.display l = Layout.display m);
  check "round trip: search" (String.equal (D.view u).search "a");
  (* Unknown columns and lines are skipped; unnamed columns keep their place after. *)
  let x = small () and l = Layout.create (D.columns t) in
  Saved.restore ~layout:l x "view\t1\ncolumn\tnope\t3\t-\tshown\ncolumn\tqty\t4\tright\tshown\nsort\tnope\tasc\nsort\tpx\tdesc\ngarbage line\nfilter\tqty\tcontains\tx\nfilter\tsym\tis\tTSLA\n";
  check "tolerant: order" (Layout.order l = [| 2; 0; 1 |]);
  check "tolerant: width" (Layout.width l 2 = 4 && Layout.width l 0 = 10);
  check "tolerant: pin" (Layout.pin l 2 = Schema.Right);
  check "tolerant: sort" ((D.view x).sort = [ (1, Schema.Desc) ]);
  check "tolerant: bad filter skipped" ((D.view x).filters.(2) = None);
  check "tolerant: filter" (D.rows x = 1 && D.row x 0 = 2);
  check "unknown version rejected" (raises (fun () -> Saved.restore x "view\t9\nsort\tpx\tasc\n"));
  check "no version rejected" (raises (fun () -> Saved.restore x "sort\tpx\tasc\n"));
  check "duplicate names rejected"
    (raises (fun () -> D.create Schema.[| column "a" Text (Str 0); column "a" Text (Str 0) |] (Source.log ~nums:0 ~texts:1 ())))

let export () =
  let cells = [ [| "=1"; "+2"; "-3"; "@x"; "a\tb\nc\rd\"e" |] ] in
  check "raw CSV" (Export.lines Csv cells = "=1,+2,-3,@x,\"a\tb\nc\rd\"\"e\"\n");
  check "raw TSV" (Export.lines Tsv cells = "=1\t+2\t-3\t@x\ta b c d\"e\n");
  let t = small () in
  let cols = all_cols t in
  let tsv = Export.table ~cols t Tsv in
  let want = "sym\tpx\tqty\nAAPL\t101.50\t10\nMSFT, Inc\t99.25\t20\nTSLA\t1234.75\t5\nq\"x\t\t1\n" in
  check ("tsv: " ^ tsv) (String.equal tsv want);
  let csv = Export.table ~cols t Csv in
  let want = "sym,px,qty\nAAPL,101.50,10\n\"MSFT, Inc\",99.25,20\nTSLA,1234.75,5\n\"q\"\"x\",,1\n" in
  check ("csv: " ^ csv) (String.equal csv want);
  check "display text" (String.equal (D.cell_text t 2 1) "1234.75");
  D.set_agg t ~col:2 (Some Schema.Sum);
  D.set_agg t ~col:1 (Some Schema.Max);
  D.set_sort t [ (1, Schema.Desc) ];
  let tsv = Export.table ~cols t Tsv in
  let want = "sym\tpx\tqty\nTSLA\t1234.75\t5\nAAPL\t101.50\t10\nMSFT, Inc\t99.25\t20\nq\"x\t\t1\nTotal\t1234.75\t36\n" in
  check ("tsv totals: " ^ tsv) (String.equal tsv want)

let selection () =
  let t = small () and s = Selection.create () in
  let l = Layout.create (D.columns t) in
  D.set_sort t [ (1, Schema.Desc) ];
  (* Rows 1..2 and one cell of row 3, in display order, sym hidden. *)
  Layout.set_hidden l ~col:0 true;
  Selection.select_rows s t 1 2;
  Selection.select_cells s t l ~row_a:3 ~col_a:0 ~row_b:3 ~col_b:0;
  let rows, cols = Selection.chosen s t l in
  let sel = Export.table ~rows ~cols t Csv in
  check ("selection: " ^ sel) (String.equal sel "px,qty\n101.50,10\n99.25,20\n,1\n");
  let sp = Selection.spans s t l in
  check "selected" (Selection.mem sp ~row:3 ~col:0 && not (Selection.mem sp ~row:3 ~col:1));
  (* The selection follows its rows through a re-sort. *)
  D.set_sort t [ (1, Schema.Asc) ];
  let sp = Selection.spans s t l in
  check "selection by entry" (Selection.mem sp ~row:0 ~col:0 && Selection.mem sp ~row:1 ~col:0 && not (Selection.mem sp ~row:2 ~col:0));
  Selection.clear s;
  check "cleared" (Selection.spans s t l = []);
  (* The current row is an entry too: it follows the row, and hides with it. *)
  Selection.set_current s t 3;
  let r = D.row t 3 in
  D.set_sort t [ (1, Schema.Desc) ];
  check "current follows its row" (D.row t (Selection.current s t) = r);
  D.set_filter t ~col:2 (Some (Schema.Gt 1000.));
  check "current hidden" (Selection.current s t = -1);
  (* A header is dropped when the table regroups: its id may now be another group's. *)
  D.set_filter t ~col:2 None;
  D.set_group t [ 0 ];
  Selection.set_current s t 2;
  let key = D.group_key t (-1 - D.row t 2) in
  D.set_text t ~row:0 ~col:0 "MSFT, Inc";
  D.set_group t [ 0 ];
  let c = Selection.current s t in
  check "header after regroup" (c = -1 || String.equal (D.group_key t (-1 - D.row t c)) key)

let follow_tail () =
  let run order =
    let src = Source.log ~nums:1 ~texts:0 () in
    let t = D.create ~order Schema.[| column "v" (Number { decimals = 0 }) (Num 0) |] src in
    D.set_viewport t ~top:0 ~height:3;
    D.set_follow t true;
    for i = 0 to 9 do
      let r = Source.add_row src in
      Source.set_num src ~row:r ~field:0 (Float.of_int i);
      D.appended t
    done;
    (t, src)
  in
  let t, _ = run D.Oldest_first in
  check "oldest-first follows the bottom" (D.top t = 7 && List.init 3 (fun i -> D.row t (D.top t + i)) = [ 7; 8; 9 ]);
  let t, src = run D.Newest_first in
  check "newest-first follows the top" (D.top t = 0 && List.init 3 (fun i -> D.row t i) = [ 9; 8; 7 ]);
  (* Not following: rows arriving above leave the screen where it was. *)
  D.set_viewport t ~top:2 ~height:3;
  let before = D.row t 2 in
  let r = Source.add_row src in
  Source.set_num src ~row:r ~field:0 10.;
  D.appended t;
  check "arrival above keeps the screen" (D.top t = 3 && D.row t 3 = before && D.row t 0 = 10);
  (* ... and so do rows leaving above. *)
  D.set_agg t ~col:0 (Some Schema.Sum);
  D.set_group t [ 0 ];
  D.set_viewport t ~top:6 ~height:3;
  let before = D.row t 6 in
  D.set_collapsed t (-1 - D.row t 0) true;
  check "leaving above keeps the screen" (D.top t = 5 && D.row t 5 = before)

(* A caller-owned source grows: reserve and write the columns, swap in a
   longer text array, set the length, then [appended]. *)
let owned_growth () =
  let px = Column.create () in
  Column.reserve px 2;
  Column.set px 0 2.;
  Column.set px 1 1.;
  let src = Source.of_columns ~nums:[| px |] ~texts:[| [| "a"; "b" |] |] ~length:2 in
  let t = D.create Schema.[| column "s" Text (Str 0); column "px" (Number { decimals = 0 }) (Num 0) |] src in
  D.set_sort t [ (1, Schema.Asc) ];
  Column.reserve px 3;
  Column.set px 2 0.;
  Source.set_texts src 0 [| "a"; "b"; "c" |];
  Source.set_length src 3;
  D.appended t;
  check "owned growth" (List.init (D.rows t) (D.row t) = [ 2; 1; 0 ] && String.equal (D.cell_text t 2 0) "c")

(* Same rows as a table told about each edit by hand, wherever it is. *)
let sync () =
  let px = Column.create () in
  Column.reserve px 6;
  List.iteri (fun i x -> Column.set px i x) [ 3.; 1.; 2.; 9.; 0.; 5. ];
  let src = Source.of_columns ~nums:[| px |] ~texts:[||] ~length:3 in
  let t = D.create Schema.[| column "px" (Number { decimals = 0 }) (Num 0) |] src in
  D.set_sort t [ (0, Schema.Asc) ];
  let shows rows = List.init (D.rows t) (D.row t) = rows in
  D.sync t ~first_edit:max_int;
  check "sync: nothing" (shows [ 1; 2; 0 ]);
  Column.set px 2 7.;
  Source.set_length src 4;
  D.sync t ~first_edit:2;
  check "sync: last row and one more" (shows [ 1; 0; 2; 3 ]);
  Column.set px 0 8.;
  Source.set_length src 6;
  D.sync t ~first_edit:0;
  check "sync: an old row" (shows [ 4; 1; 5; 2; 0; 3 ])

(* The review's findings, each failing before its fix. *)
let regressions () =
  let mk vals =
    let src = Source.log ~nums:2 ~texts:1 () in
    List.iter (fun (x, w) -> let r = Source.add_row src in Source.set_num src ~row:r ~field:0 x; Source.set_num src ~row:r ~field:1 w) vals;
    D.create Schema.[| column "s" Text (Str 0); column "x" (Number { decimals = 0 }) (Num 0); column "w" (Number { decimals = 0 }) (Num 1) |] src
  in
  let total t = D.agg_value t ~group:0 ~col:1 in
  let t = mk [ (1e16, 1.); (1., 1.) ] in
  D.set_agg t ~col:1 (Some Sum);
  D.set_num t ~row:0 ~col:1 #0.;
  check "sum: 1e16 + 1 - 1e16" (total t = 1.);
  let t = mk [ (1., 1.); (2., 1.) ] in
  D.set_agg t ~col:1 (Some Sum);
  D.set_num t ~row:0 ~col:1 (Float_u.of_float Float.infinity);
  check "sum: infinite" (total t = Float.infinity);
  D.set_num t ~row:0 ~col:1 #1.;
  check "sum: infinity gone" (total t = 3.);
  let t = mk [ (1., 0.1); (2., 0.2); (5., 0.) ] in
  D.set_agg t ~col:1 (Some (Wmean 2));
  D.set_num t ~row:0 ~col:2 #0.;
  D.set_num t ~row:1 ~col:2 #0.;
  check "wmean: weights back to zero" (Float.is_nan (total t));
  let t = mk [ (1., 1.); (2., 1.); (3., 1.) ] in
  D.set_agg t ~col:1 (Some Max);
  D.set_num t ~row:2 ~col:1 #4.;
  check "max: the max row rising" (total t = 4.);
  D.set_num t ~row:2 ~col:1 #0.;
  check "max: the max row falling" (total t = 2.);
  D.set_agg t ~col:1 (Some Last);
  D.set_filter t ~col:1 (Some (Schema.Gt 0.5));
  D.set_num t ~row:2 ~col:1 #5.;
  check "last: the last row" (total t = 5.);
  D.set_num t ~row:2 ~col:1 #0.;
  check "last: the last row leaving" (total t = 2.);
  D.set_filter t ~col:1 None;
  check "row out of range" (raises (fun () -> D.row t 3) && raises (fun () -> D.row t (-1)));
  check "version of a missing entry" (raises (fun () -> D.version_of t 3) && raises (fun () -> D.version_of t (-5)));
  check "agg of a missing group" (raises (fun () -> D.agg_value t ~group:7 ~col:1));
  let v = D.version_of t 0 in
  D.set_num t ~row:0 ~col:1 #1.;
  check "unchanged write keeps the version" (D.version_of t 0 = v);
  D.set_num t ~row:0 ~col:1 #9.;
  check "a change moves it" (D.version_of t 0 <> v)

let churn () =
  let t = small () in
  D.set_agg t ~col:1 (Some Sum);
  D.set_agg t ~col:2 (Some Min);
  D.set_group t [ 0 ];
  let group = -1 - D.row t 0 in
  for i = 1 to 10_000 do
    let x = if i mod 2 = 0 then 1e16 else 0.25 in
    D.set_num t ~row:0 ~col:1 (Float_u.of_float x);
    D.set_text t ~row:0 ~col:0 (if i mod 2 = 0 then "AAPL" else "TSLA");
    check "churn: total" (D.agg_value t ~group:0 ~col:1 = x +. 1334.);
    check "churn: empty and returning group"
      (if i mod 2 = 0 then D.agg_value t ~group ~col:2 = 10. else Float.is_nan (D.agg_value t ~group ~col:2))
  done

let edit_scroll () =
  let t = small () in
  D.set_sort t [ (1, Asc) ];
  D.set_viewport t ~top:2 ~height:2;
  let before = D.row t 2 in
  D.set_num t ~row:1 ~col:1 #98.;
  check "same rank above screen" (D.top t = 2 && D.row t (D.top t) = before);
  D.set_num t ~row:1 ~col:1 #2000.;
  check "moves below screen" (D.top t = 1 && D.row t (D.top t) = before);
  D.set_num t ~row:2 ~col:1 #1235.;
  check "same rank at top" (D.top t = 1);
  D.set_follow t false;
  check "already stopped following" (D.top t = 1)

let invalid_view () =
  let t = small () in
  let before = Saved.save t in
  let v = D.view t in
  v.aggs.(0) <- Some Sum;
  check "bad aggregate rejected"
    (raises (fun () -> D.set_view t { v with groups = [ 1 ]; sort = [ (1, Desc) ]; search = "x" }));
  check "view unchanged" (Saved.save t = before);
  let v = D.view t in
  v.filters.(0) <- Some (Is "TSLA");
  v.filters.(1) <- Some (Contains "bad");
  check "bad filter rejected" (raises (fun () -> D.set_view t v) && Saved.save t = before);
  D.set_num t ~row:0 ~col:1 #10.;
  check "old placement still valid" (actual t = [ R 0; R 1; R 2; R 3 ])

let invalid_layout () =
  let l = Layout.create cols in
  let before = Layout.order l in
  check "reject reorder" (raises (fun () -> Layout.reorder l [ 2; max_int ]));
  check "order unchanged" (Layout.order l = before);
  check "reject move" (raises (fun () -> Layout.move l ~col:(-1) ~to_:0) && Layout.order l = before)

let outside () =
  let src = Source.log ~nums:1 ~texts:1 () in
  ignore (Source.add_row src);
  let schema = Schema.[| column "s" Text (Str 0); column "x" Bar (Num 0) |] in
  let t = D.create schema src in
  check "unused capacity is not a row" (raises (fun () -> D.set_text t ~row:1 ~col:0 "bad"));
  List.iter (fun i ->
      check "source read" (raises (fun () -> Source.num src 0 i));
      check "source write" (raises (fun () -> Source.set_text src ~row:0 ~field:i "bad"));
      check "bad column" (raises (fun () -> D.set_num t ~row:0 ~col:i #1.));
      check "bad row" (raises (fun () -> D.set_text t ~row:i ~col:0 "bad"));
      check "bad group" (raises (fun () -> D.group_level t i) && raises (fun () -> D.group_parent t i));
      check "bad entry" (raises (fun () -> D.cell_text t i 0)))
    [ min_int; max_int; 2 ];
  schema.(0) <- schema.(1);
  (D.columns t).(0) <- schema.(1);
  D.set_text t ~row:0 ~col:0 "ok";
  check "immutable schema" (D.cell_text t 0 0 = "ok")

let source_length () =
  let texts = [| [| "a"; "b" |] |] in
  let src = Source.of_columns ~nums:[||] ~texts ~length:1 in
  check "no shrinking" (raises (fun () -> Source.set_length src 0));
  check "no negative length" (raises (fun () -> Source.of_columns ~nums:[||] ~texts ~length:(-1)));
  check "short text" (raises (fun () -> Source.set_texts src 0 [||]));
  check "length fits every text" (raises (fun () -> Source.set_length src 3) && Source.length src = 1);
  texts.(0) <- [||];
  Source.set_length src 2;
  check "field arrays retained" (Source.text src 0 1 = "b");
  let log = Source.log ~nums:0 ~texts:2 () in
  check "log grows by add_row" (raises (fun () -> Source.set_length log 1));
  check "no mismatched log capacity" (raises (fun () -> Source.set_texts log 1 [||]))

let overflow_sum () =
  let t = small () in
  D.set_num t ~row:0 ~col:1 #1e308;
  D.set_num t ~row:1 ~col:1 #1e308;
  D.set_agg t ~col:1 (Some Sum);
  let total () = D.agg_value t ~group:0 ~col:1 in
  check "overflow" (total () = infinity);
  D.set_num t ~row:0 ~col:1 #0.;
  check "finite total after overflow" (total () = 1e308);
  D.set_num t ~row:0 ~col:1 #1e308;
  D.set_num t ~row:0 ~col:2 #1.;
  D.set_num t ~row:1 ~col:2 #1.;
  D.set_agg t ~col:1 (Some (Wmean 2));
  D.set_num t ~row:0 ~col:1 #0.;
  check "finite weighted total after overflow" (total () = 1e308 /. 7.)

let plain_group () =
  let t = small () in
  D.set_num t ~row:0 ~col:2 #12345.;
  D.set_group t [ 2 ];
  let i = D.find t 0 - 1 in
  check "group display" (D.cell_text t (D.row t i) 2 = "12,345");
  check "group export" (Export.table ~rows:[ i ] ~cols:[| 2 |] t Csv = "qty\n12345\n")

(* Some coins trade in steps of a ten-billionth. *)
let small_ticks () =
  List.iter
    (fun (tick, v, expected) -> check expected (String.equal (Schema.format ~plain:true (Price { tick }) v) expected))
    [ (0.25, 1.25, "1.25"); (5., 15., "15"); (1. /. 32., 0.03125, "0.03125"); (1e-8, 3e-8, "0.00000003");
      (1e-9, 2e-9, "0.000000002") ]

(* A filter keeps its own copy of the values it was given, and hands out copies. *)
let own_filter () =
  let t = small () in
  let wanted = [| 10. |] in
  D.set_filter t ~col:2 (Some (One_of wanted));
  let unchanged () =
    D.changed t 1;
    check "one row passes" (D.rows t = 1 && D.row t 0 = 0)
  in
  unchanged ();
  wanted.(0) <- 20.;
  unchanged ();
  (match (D.view t).filters.(2) with Some (One_of a) -> a.(0) <- 20. | _ -> check "still set" false);
  unchanged ();
  let names = [| "AAPL" |] in
  D.set_filter t ~col:2 None;
  D.set_filter t ~col:0 (Some (Any_of names));
  names.(0) <- "MSFT, Inc";
  unchanged ()

let () =
  List.iter
    (fun (name, f) ->
      try f (); Printf.printf "ok   %s\n%!" name
      with e -> Printf.printf "FAIL %s: %s\n%!" name (Printexc.to_string e); exit 1)
    [ ("churn", churn); ("edit_scroll", edit_scroll);
      ("invalid_view", invalid_view);
      ("invalid_layout", invalid_layout);
      ("outside", outside);
      ("source_length", source_length);
      ("overflow_sum", overflow_sum);
      ("plain_group", plain_group);
      ("small_ticks", small_ticks); ("own_filter", own_filter);
      ("saved view", saved_view); ("export", export); ("selection", selection); ("follow tail", follow_tail);
      ("owned growth", owned_growth); ("sync", sync); ("regressions", regressions) ];
  QCheck_base_runner.run_tests_main [ exact_floats; random_views; random_streams ]
