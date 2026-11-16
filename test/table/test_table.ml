(* Datatable against a naive reference: filter a list, stable-sort it, group
   it. Random sequences of appends, edits, filter, search, sort, grouping,
   aggregate and collapse changes must give the same visible rows, group
   headers and aggregates after every step. Then fixed tests for saved
   views, export, following the tail and the windowed source. *)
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
let pxs = [| Float.nan; 0.; 0.25; 0.5; 1.; 1.25; 2.; 3.5 |]

type op =
  | Append of int * int * int * int * int (* sym px qty chg book *)
  | Edit of int * int * int * bool (* row (mod n), column, value index, through the table *)
  | Filter of int * Schema.pred option
  | Search of string
  | Sort of (int * Schema.dir) list
  | Group of int list
  | Agg of int * Schema.agg option
  | Collapse of int * bool (* visible header (mod headers) *)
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
          (option (oneof_list Schema.[ Sum; Mean; Wmean 2; Min; Max; Count; Last ])) );
      (2, map2 (fun k b -> Collapse (k, b)) (int_range 0 1000) bool);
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

let expected_agg m rows c a =
  let num r c = match cols.(c).field with Schema.Num f -> Source.num m.src f r | Schema.Str _ -> Float.nan in
  let vs = List.filter (fun v -> not (Float.is_nan v)) (List.map (fun r -> num r c) rows) in
  let nvs = List.length vs in
  match a with
  | Schema.Count -> Float.of_int (List.length rows)
  | Schema.Sum -> List.fold_left ( +. ) 0. vs
  | Schema.Mean -> if nvs = 0 then Float.nan else List.fold_left ( +. ) 0. vs /. Float.of_int nvs
  | Schema.Min -> if nvs = 0 then Float.nan else List.fold_left Float.min Float.infinity vs
  | Schema.Max -> if nvs = 0 then Float.nan else List.fold_left Float.max Float.neg_infinity vs
  | Schema.Last -> if rows = [] then Float.nan else num (List.fold_left max (-1) rows) c
  | Schema.Wmean w ->
      let ws = List.filter (fun (v, w) -> not (Float.is_nan v || Float.is_nan w)) (List.map (fun r -> (num r c, num r w)) rows) in
      let sw = List.fold_left (fun a (_, w) -> a +. w) 0. ws in
      if sw = 0. then Float.nan else List.fold_left (fun a (v, w) -> a +. (v *. w)) 0. ws /. sw

let close a b = (Float.is_nan a && Float.is_nan b) || Float.abs (a -. b) <= 1e-6 *. Float.max 1. (Float.abs b)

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

let random_streams =
  let count = match Sys.getenv_opt "TABLE_SMALL" with Some _ -> 30 | None -> 300 in
  QCheck.Test.make ~count ~name:"table: random streams match filter-sort-group of a list"
    QCheck.(pair bool (make ~print:(fun l -> String.concat "; " (List.map show_op l)) Gen.(list_size (int_range 1 300) gen_op)))
    (fun (newest, ops) ->
      let src = Source.log ~nums:3 ~texts:2 () in
      let t = D.create ~order:(if newest then D.Newest_first else D.Oldest_first) cols src in
      let m = { src; newest; filters = Array.make 5 None; search = []; sort = []; group = []; aggs = Array.make 5 None; collapsed = [] } in
      let step op =
        match op with
        | Append (a, b, c, d, e) ->
            let r = Source.add_row src in
            Source.set_text src ~row:r ~field:0 (text_value 0 a);
            Source.set_num src ~row:r ~field:0 (num_value 1 b);
            Source.set_num src ~row:r ~field:1 (num_value 2 c);
            Source.set_num src ~row:r ~field:2 (num_value 3 d);
            Source.set_text src ~row:r ~field:1 (text_value 4 e);
            D.appended t
        | Edit (r, c, v, through) ->
            let n = Source.length src in
            if n > 0 then begin
              let r = r mod n in
              match cols.(c).field with
              | Schema.Num f ->
                  if through then D.set_num t ~row:r ~col:c (Float_u.of_float (num_value c v)) ~now:#1.
                  else (Source.set_num src ~row:r ~field:f (num_value c v); D.changed t r)
              | Schema.Str f ->
                  if through then D.set_text t ~row:r ~col:c (text_value c v) ~now:#1.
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
        | Group l -> m.group <- l; m.collapsed <- []; D.set_group t l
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
        | Refresh -> m.collapsed <- []; D.refresh t
      in
      List.for_all
        (fun op ->
          step op;
          let want = reference m and got = actual t in
          (got = want
          || QCheck.Test.fail_reportf "after %s:\n got  %s\n want %s" (show_op op) (show_entries got) (show_entries want))
          && aggs_agree t m
          && List.for_all (fun i -> D.find t (D.row t i) = i) (List.init (D.rows t) Fun.id))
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

let saved_view () =
  let t = small () in
  let l = D.layout t in
  Layout.move l ~col:2 ~to_:0;
  Layout.set_width l ~col:1 17;
  Layout.set_pin l ~col:0 Schema.Left;
  Layout.set_hidden l ~col:2 true;
  D.set_filter t ~col:1 (Some (Schema.Between (0.1, 1e300)));
  D.set_filter t ~col:0 (Some (Schema.Any_of [| "AAPL"; "tab\there"; "MSFT, Inc" |]));
  D.set_sort t [ (2, Schema.Desc); (0, Schema.Asc) ];
  D.set_group t [ 0 ];
  D.set_agg t ~col:2 (Some (Schema.Wmean 1));
  let s = D.save t in
  let u = small () in
  D.restore u s;
  check "round trip: same text" (String.equal (D.save u) s);
  check "round trip: same rows" (List.init (D.rows t) (D.row t) = List.init (D.rows u) (D.row u));
  check "round trip: display" (Layout.display (D.layout t) = Layout.display (D.layout u));
  (* An exact float that has no short decimal form. *)
  let v = small () in
  D.set_filter v ~col:1 (Some (Schema.Lt (Float.of_string "0x1.123456789abcdp+3")));
  let w = small () in
  D.restore w (D.save v);
  check "exact float" (match D.filter w 1 with Some (Schema.Lt x) -> x = Float.of_string "0x1.123456789abcdp+3" | _ -> false);
  (* Unknown columns and lines are skipped; unnamed columns keep their place after. *)
  let x = small () in
  D.restore x "view\t9\ncolumn\tnope\t3\t-\tshown\ncolumn\tqty\t4\tright\tshown\nsort\tnope\tasc\nsort\tpx\tdesc\ngarbage line\nfilter\tqty\tcontains\tx\nfilter\tsym\tis\tTSLA\n";
  let l = D.layout x in
  check "tolerant: order" (Layout.order l = [| 2; 0; 1 |]);
  check "tolerant: width" (Layout.width l 2 = 4 && Layout.width l 0 = 10);
  check "tolerant: pin" (Layout.pin l 2 = Schema.Right);
  check "tolerant: sort" (D.sort x = [ (1, Schema.Desc) ]);
  check "tolerant: bad filter skipped" (D.filter x 2 = None);
  check "tolerant: filter" (D.rows x = 1 && D.row x 0 = 2)

let export () =
  let t = small () in
  let tsv = D.export t D.Tsv in
  let want = "sym\tpx\tqty\nAAPL\t101.50\t10\nMSFT, Inc\t99.25\t20\nTSLA\t1234.75\t5\nq\"x\t\t1\n" in
  check ("tsv: " ^ tsv) (String.equal tsv want);
  let csv = D.export t D.Csv in
  let want = "sym,px,qty\nAAPL,101.50,10\n\"MSFT, Inc\",99.25,20\nTSLA,1234.75,5\n\"q\"\"x\",,1\n" in
  check ("csv: " ^ csv) (String.equal csv want);
  check "display text" (String.equal (D.cell_text t 2 1) "1234.75");
  D.set_agg t ~col:2 (Some Schema.Sum);
  D.set_agg t ~col:1 (Some Schema.Max);
  D.set_sort t [ (1, Schema.Desc) ];
  let tsv = D.export t D.Tsv in
  let want = "sym\tpx\tqty\nTSLA\t1234.75\t5\nAAPL\t101.50\t10\nMSFT, Inc\t99.25\t20\nq\"x\t\t1\nTotal\t1234.75\t36\n" in
  check ("tsv totals: " ^ tsv) (String.equal tsv want);
  (* Selection: rows 1..2 and one cell of row 3, in display order, sym hidden. *)
  Layout.set_hidden (D.layout t) ~col:0 true;
  D.select_rows t 1 2;
  D.select_cells t ~row_a:3 ~col_a:1 ~row_b:3 ~col_b:1;
  let sel = D.export ~selection:true t D.Csv in
  check ("selection: " ^ sel) (String.equal sel "px,qty\n101.50,10\n99.25,20\n,1\n");
  check "selected" (D.selected t ~row:3 ~col:1 && not (D.selected t ~row:3 ~col:0));
  (* The selection follows its rows through a re-sort. *)
  D.set_sort t [ (1, Schema.Asc) ];
  check "selection by entry" (D.selected t ~row:0 ~col:0 && D.selected t ~row:1 ~col:0 && not (D.selected t ~row:2 ~col:0));
  D.clear_selection t;
  check "cleared" (not (D.selected t ~row:0 ~col:0));
  (* The current row is an entry too: it follows the row, and hides with it. *)
  D.set_current t 3;
  let r = D.row t 3 in
  D.set_sort t [ (1, Schema.Desc) ];
  check "current follows its row" (D.row t (D.current t) = r);
  D.set_filter t ~col:2 (Some (Schema.Gt 1000.));
  check "current hidden" (D.current t = -1)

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
  check "scrolled away stays put" (D.top t = 3 && D.row t 3 = before && D.row t 0 = 10);
  (* Flash: the caller's time and the direction. *)
  D.set_num t ~row:4 ~col:0 #3. ~now:#5.;
  check "flash down" (D.changed_at t ~row:4 ~col:0 = 5. && D.change_dir t ~row:4 ~col:0 = -1);
  check "no flash" (D.changed_at t ~row:5 ~col:0 = Float.neg_infinity)

let windowed () =
  let back = Source.log ~nums:1 ~texts:1 () in
  for i = 0 to 999 do
    let r = Source.add_row back in
    Source.set_num back ~row:r ~field:0 (Float.of_int (i * 2));
    Source.set_text back ~row:r ~field:0 ("r" ^ string_of_int i)
  done;
  let asked = Queue.create () in
  let src = Source.windowed ~nums:1 ~texts:1 ~cache:64 ~length:1000 ~request:(fun ~lo ~hi -> Queue.add (lo, hi) asked) () in
  let t = D.create Schema.[| column "v" (Number { decimals = 0 }) (Num 0); column "s" Text (Str 0) |] src in
  D.set_viewport t ~top:500 ~height:10;
  check "asked once" (Queue.length asked = 1 && Queue.peek asked = (490, 520));
  check "not yet" ((not (Source.present src 500)) && String.equal (D.cell_text t 500 1) "");
  D.set_viewport t ~top:500 ~height:10;
  check "not asked twice" (Queue.length asked = 1);
  let v0 = D.version t 500 in
  Queue.iter (fun (lo, hi) -> Source.serve src ~from:back ~lo ~hi) asked;
  Queue.clear asked;
  check "served" (D.rows t = 1000 && D.row t 500 = 500 && String.equal (D.cell_text t 505 1) "r505" && Source.num src 0 505 = 1010.);
  check "version moved" (D.version t 500 <> v0);
  (* A view change drops the cache and asks again. *)
  D.set_sort t [ (0, Schema.Desc) ];
  check "requery" (Queue.length asked = 1 && not (Source.present src 500));
  (* The server reads the query back. *)
  D.set_search t "r5";
  D.set_group t [ 1 ];
  check "query readable" (D.search t = "r5" && D.groups t = [ 1 ] && D.sort t = [ (0, Schema.Desc) ])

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

let () =
  List.iter
    (fun (name, f) ->
      try f (); Printf.printf "ok   %s\n%!" name
      with e -> Printf.printf "FAIL %s: %s\n%!" name (Printexc.to_string e); exit 1)
    [ ("saved view", saved_view); ("export", export); ("follow tail", follow_tail); ("windowed", windowed); ("owned growth", owned_growth) ];
  QCheck_base_runner.run_tests_main [ random_streams ]
