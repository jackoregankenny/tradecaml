(* A watchlist sorted by change. Updates use source rows even after sorting. *)
open Tradecaml.Table

let () =
  let src = Source.log ~nums:1 ~texts:1 () in
  let add symbol change =
    let row = Source.add_row src in
    Source.set_text src ~row ~field:0 symbol;
    Source.set_num src ~row ~field:0 change;
    row
  in
  let aapl = add "AAPL" 0.5 in
  let msft = add "MSFT" 1.25 in
  let t = Datatable.create
      Schema.[| column "symbol" Text (Str 0); column "change" (Change { decimals = 2 }) (Num 0) |] src in
  Datatable.set_sort t [ (1, Desc) ];
  assert (Datatable.row t 0 = msft);
  let version = Datatable.version_of t aapl in
  Datatable.set_num t ~row:aapl ~col:1 #2.5;
  assert (Datatable.version_of t aapl <> version);
  let screen = Array.make 2 0 in
  let shown = Datatable.window t ~top:0 screen in
  assert (shown = 2 && screen = [| aapl; msft |]);
  assert (String.equal (Datatable.cell_text t screen.(0) 1) "+2.50")
