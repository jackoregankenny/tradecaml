type format = Tsv | Csv

let needs_quotes s = String.exists (fun c -> c = ',' || c = '"' || c = '\n' || c = '\r') s

let csv_field s =
  if needs_quotes s then "\"" ^ String.concat "\"\"" (String.split_on_char '"' s) ^ "\"" else s

let tsv_field s = String.map (fun c -> if c = '\t' || c = '\n' || c = '\r' then ' ' else c) s

let lines fmt rows =
  let field, sep = match fmt with Csv -> (csv_field, ",") | Tsv -> (tsv_field, "\t") in
  let line cells = String.concat sep (Array.to_list (Array.map field cells)) ^ "\n" in
  String.concat "" (List.map line rows)

let totals dt cols =
  let aggs = (Datatable.view dt).aggs in
  let shown c = Option.is_some aggs.(c) in
  let cell i c = if shown c then Datatable.cell_text ~plain:true dt (-1) c else if i = 0 then "Total" else "" in
  if Array.exists shown cols then [ Array.mapi cell cols ] else []

let table ?rows ~cols dt fmt =
  let schema = Datatable.columns dt in
  let names = Array.map (fun c -> schema.(c).Schema.name) cols in
  let all = Option.is_none rows in
  let rows = Option.value rows ~default:(List.init (Datatable.rows dt) Fun.id) in
  let body = List.map (fun i -> Array.map (Datatable.cell_text ~plain:true dt (Datatable.row dt i)) cols) rows in
  lines fmt ((names :: body) @ if all then totals dt cols else [])
