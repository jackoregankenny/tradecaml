let needs_quotes s = String.exists (fun c -> c = ',' || c = '"' || c = '\n' || c = '\r') s

let csv_field s =
  if needs_quotes s then "\"" ^ String.concat "\"\"" (String.split_on_char '"' s) ^ "\"" else s

let tsv_field s = String.map (fun c -> if c = '\t' || c = '\n' || c = '\r' then ' ' else c) s

let lines ~csv rows =
  let field, sep = if csv then (csv_field, ",") else (tsv_field, "\t") in
  let line cells = String.concat sep (Array.to_list (Array.map field cells)) ^ "\n" in
  String.concat "" (List.map line rows)
