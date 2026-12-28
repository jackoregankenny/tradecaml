(* What every demo needs from its page. *)

open Tradecaml
open Tradecaml_web

let element id = Jsx.meth Jsx.document "getElementById" [| Jsx.str id |]
let text id s = Jsx.set (element id) "textContent" (Jsx.str s)
let click id f = Jsx.listen (element id) "click" (fun _ -> f ())

(* A setting from the page's address, as in ?theme=light. *)
let param name =
  let query = Jsx.get (Jsx.get Jsx.window "location") "search" in
  let params = Jsx.new_ (Jsx.get Jsx.global "URLSearchParams") [| query |] in
  let value = Jsx.meth params "get" [| Jsx.str name |] in
  if Jsx.is_nullish value then None else Some (Jsx.to_string value)

(* Whether the visitor's browser says yes to a question such as "is it set to dark?" *)
let prefers what = Jsx.to_bool (Jsx.get (Jsx.meth Jsx.window "matchMedia" [| Jsx.str what |]) "matches")

(* The theme asked for in the address, or else the one your computer uses. *)
let theme =
  let light = match param "theme" with
    | Some name -> String.equal name "light"
    | None -> prefers "(prefers-color-scheme: light)"
  in
  let theme = if light then Theme.light else Theme.dark in
  Jsx.set (Jsx.get (Jsx.get Jsx.document "documentElement") "dataset") "theme" (Jsx.str theme.name);
  theme
