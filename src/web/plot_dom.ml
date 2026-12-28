open Tradecaml

let styles el = List.iter (fun (k,v) -> Jsx.style el k v)
let attr el k s = ignore (Jsx.meth el "setAttribute" [| Jsx.str k; Jsx.str s |])
let content el s = Jsx.set el "textContent" (Jsx.str s)
let px n = Text.fixed 1 n ^ "px"
let append parent tag =
  let el = Jsx.el tag in
  Jsx.append_child parent el; el

let truncate el =
  styles el ["whiteSpace", "nowrap"; "textOverflow", "ellipsis"; "overflow", "hidden"]

let status root =
  let status = append root "div" in
  attr status "role" "status";
  styles status ["position", "absolute"; "width", "1px"; "height", "1px"; "overflow", "hidden"; "clipPath", "inset(50%)"];
  status
