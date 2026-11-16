(* Real market data fetched by scripts/fetch-data.sh into data/ (or
   $TRADECAML_DATA). Checks that need a file skip when it's missing, so
   ordinary runs stay offline. *)

let root =
  match Sys.getenv_opt "TRADECAML_DATA" with
  | Some d -> d
  | None ->
      (* Tests run inside _build: walk up to the checkout (it has .git). *)
      let rec up d =
        if Sys.file_exists (Filename.concat d ".git") then Filename.concat d "data"
        else
          let p = Filename.dirname d in
          if p = d then "data" else up p
      in
      up (Sys.getcwd ())

let path name =
  let p = Filename.concat root name in
  if Sys.file_exists p then Some p else None

let with_file name ~fetch f =
  match path name with
  | Some p -> f p
  | None -> Printf.printf "skip: %s (scripts/fetch-data.sh %s)\n%!" name fetch

let read p = In_channel.with_open_bin p In_channel.input_all
