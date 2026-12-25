(* Every public module once, so the guard sees all of it linked. *)
open Table
module D = Datatable

let () =
  let src = Source.log ~nums:2 ~texts:1 () in
  List.iteri
    (fun i s ->
      let r = Source.add_row src in
      Source.set_text src ~row:r ~field:0 s;
      Source.set_num src ~row:r ~field:0 (Float.of_int (i * 7 mod 5));
      Source.set_num src ~row:r ~field:1 (Float.of_int i))
    [ "a"; "b"; "a"; "c"; "b" ];
  let cols =
    Schema.[| column "s" Text (Str 0); column "px" (Price { tick = 0.5 }) (Num 0); column "q" (Number { decimals = 0 }) (Num 1) |]
  in
  let t = D.create cols src and l = Layout.create cols and sel = Selection.create () in
  D.set_sort t [ (1, Schema.Desc) ];
  D.set_group t [ 0 ];
  D.set_agg t ~col:2 (Some (Schema.Wmean 1));
  D.set_agg t ~col:1 (Some Schema.Max);
  D.set_num t ~row:2 ~col:1 #4.5;
  Layout.set_pin l ~col:2 Schema.Left;
  Selection.select_rows sel t 0 2;
  let buf = Array.make 8 0 in
  let n = D.window t ~top:0 buf in
  let rows, cols = Selection.chosen sel t l in
  let s = Saved.save ~layout:l t in
  Saved.restore ~layout:l t s;
  print_string (Export.table ~rows ~cols t Export.Csv);
  print_string (Export.table ~cols:(Layout.display l) t Export.Tsv);
  D.set_group t [ 1 ];
  print_string (Export.table ~cols:(Layout.display l) t Export.Tsv);
  print_endline (string_of_int n ^ " " ^ string_of_int (D.version_of t buf.(0)) ^ " " ^ Saved.exact 0.1)

let () =
  let src = Source.log ~nums:1 ~texts:0 () in
  let t = D.create ~block:4 Schema.[| column "x" Bar (Num 0) |] src in
  D.set_sort t [ (0, Desc) ];
  D.set_group t [ 0 ];
  D.set_agg t ~col:0 (Some Sum);
  for i = 0 to 199 do
    let row = Source.add_row src in
    Source.set_num src ~row ~field:0 (Float.of_int i);
    D.appended t;
    assert (D.rows t = 2 * (i + 1) && D.row t 1 = i);
    assert (D.find t i = 1 && D.agg_value t ~group:0 ~col:0 = Float.of_int (i * (i + 1) / 2))
  done;
  assert (D.find t min_int = -1 && D.find t max_int = -1);
  assert (D.window t ~top:max_int [| 0 |] = 0);
  D.set_viewport t ~top:max_int ~height:1;
  let row = Source.add_row src in
  Source.set_num src ~row ~field:0 200.;
  D.appended t;
  assert (D.top t = D.rows t - 1)

let () =
  (* The initial eight-block pool would wrap to zero cells. Reject this
     at creation, before an insertion could write past the empty array. *)
  let src = Source.log ~nums:0 ~texts:0 () in
  assert (match D.create ~block:(max_int / 4 + 1) [||] src with
    | exception Invalid_argument _ -> true
    | _ -> false)
