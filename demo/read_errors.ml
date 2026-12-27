(* Read the very diagnostics checked by test/blind_types. A second location
   in the same file belongs to the same error (the first use in twice.ml). *)
let location line =
  Scanf.sscanf line "File %S, line %d, characters %d-%d:"
    (fun file row first last -> file, row, first, last)

let diagnostic lines file =
  let here line = String.starts_with ~prefix:("File \"" ^ file ^ "\"") line in
  let rec message = function
    | [] -> []
    | line :: _ when String.starts_with ~prefix:"File " line && not (here line) -> []
    | line :: rest -> line :: message rest
  in
  let rec find = function
    | header :: _source :: _carets :: rest when here header ->
        let _, row, first, last = location header in
        row, first, last, String.concat "\n" (message rest)
    | _ :: rest -> find rest
    | [] -> failwith ("Missing error for " ^ file)
  in
  find lines

let emit lines path =
  let file = Filename.basename path in
  let row, first, last, message = diagnostic lines file in
  let source = In_channel.with_open_text path In_channel.input_all in
  let rec start row offset =
    if row = 1 then offset else start (row - 1) (String.index_from source offset '\n' + 1)
  in
  let offset = start row 0 in
  let before = String.sub source 0 (offset + first) in
  let marked = String.sub source (offset + first) (last - first) in
  let after = String.sub source (offset + last) (String.length source - offset - last) in
  Printf.printf "let %s = { file = %S; before = %S; marked = %S; after = %S; message = %S }\n"
    (Filename.chop_extension file) file before marked after message

let () =
  print_endline "type t = { file : string; before : string; marked : string; after : string; message : string }";
  let lines = In_channel.with_open_text Sys.argv.(1) In_channel.input_lines in
  for i = 2 to Array.length Sys.argv - 1 do emit lines Sys.argv.(i) done
