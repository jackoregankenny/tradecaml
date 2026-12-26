open Table
module Trades = Md.Trades
module S = Micro.Sweeps

let () =
  let tape = Trades.create () and s = S.create () in
  let c = S.columns s in
  let src = Source.of_columns ~nums:[| c.time; c.side; c.size; c.vwap; c.prints |] ~texts:[||] ~length:0 in
  let integer = Schema.Number { decimals = 0 } in
  let schema = Schema.[| column "time" integer (Num 0); column "side" (Change { decimals = 0 }) (Num 1);
                         column "size" integer (Num 2); column "VWAP" (Price { tick = 0.01 }) (Num 3);
                         column "prints" integer (Num 4) |] in
  let t = Datatable.create ~order:Newest_first schema src in
  Datatable.set_filter t ~col:2 (Some (Between (3., infinity)));
  let screen = Array.make 2 0 in
  Datatable.set_viewport t ~top:0 ~height:(Array.length screen);
  Datatable.set_follow t true;
  let update () =
    S.update s tape;
    let n = Source.length src and first = S.first_edit s in
    Source.set_length src (S.length s);
    if first < n - 1 then Datatable.refresh t
    else begin
      if first < n then Datatable.changed t first;
      Datatable.appended t
    end
  in
  Trades.append tape ~time:1. ~price:100. ~size:2. ~side:Buy;
  update ();
  assert (Datatable.rows t = 0);
  Trades.append tape ~time:1. ~price:101. ~size:2. ~side:Buy;
  Trades.append tape ~time:2. ~price:100. ~size:3. ~side:Sell;
  update ();
  assert (Datatable.rows t = 2 && Datatable.row t 0 = 1);
  let older = Trades.create () in
  Trades.append older ~time:0. ~price:99. ~size:5. ~side:Sell;
  Trades.prepend tape older;
  update ();
  let shown = Datatable.window t ~top:(Datatable.top t) screen in
  let text i = Array.mapi (fun col _ -> Datatable.cell_text t screen.(i) col) schema in
  assert (Datatable.rows t = 3 && shown = 2);
  assert (text 0 = [| "2"; "-1"; "3"; "100.00"; "1" |]);
  assert (text 1 = [| "1"; "+1"; "4"; "100.50"; "2" |])
