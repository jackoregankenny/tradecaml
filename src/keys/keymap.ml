type platform = Mac | Other
type chord = { mods : int; key : string }
type seq = chord list

module Bit = struct
  let ctrl = 1
  let alt = 2
  let shift = 4
  let meta = 8
  let mod_ = 16  (* Cmd or Ctrl, until resolved by the platform *)
end

let has m bit = m land bit <> 0

(* ---- Key names ---- *)

let named =
  [ "Enter"; "Escape"; "Tab"; "Backspace"; "Delete"; "Insert"; "Home"; "End"; "PageUp"; "PageDown";
    "ArrowUp"; "ArrowDown"; "ArrowLeft"; "ArrowRight"; "Space" ]

(* Lower-case spelling to canonical name. *)
let names =
  List.map (fun k -> (String.lowercase_ascii k, k)) named
  @ [ ("esc", "Escape"); ("return", "Enter"); ("del", "Delete"); ("up", "ArrowUp"); ("down", "ArrowDown");
      ("left", "ArrowLeft"); ("right", "ArrowRight"); ("pgup", "PageUp"); ("pgdn", "PageDown") ]

(* Lists, not Hashtbl, throughout: Hashtbl links polymorphic compare into
   the JS bundle, and every table here is small. *)
let lookup table s = List.find_map (fun (a, v) -> if String.equal a s then Some v else None) table
let digits s = String.for_all (fun c -> c >= '0' && c <= '9') s

(* "F8" -> 8, anything else 0. *)
let fkey s =
  let n = String.length s in
  if n < 2 || n > 3 || Char.uppercase_ascii s.[0] <> 'F' || s.[1] = '0' then 0
  else
    let d = String.sub s 1 (n - 1) in
    if digits d && int_of_string d <= 35 then int_of_string d else 0

type name = Letter of char * bool  (** upper case *) | Char of string | Named of string

let is_letter c = c >= 'a' && c <= 'z'

let one_char s =
  let d = String.get_utf_8_uchar s 0 in
  Uchar.utf_decode_is_valid d && Uchar.utf_decode_length d = String.length s && Char.code s.[0] > 32
  && Char.code s.[0] <> 127

let name_of s =
  let single = String.length s = 1 in
  match s with
  | "" -> None
  | " " -> Some (Named "Space")
  | _ when single && is_letter (Char.lowercase_ascii s.[0]) -> Some (Letter (Char.lowercase_ascii s.[0], s.[0] < 'a'))
  | _ when one_char s -> Some (Char s)
  | _ when fkey s > 0 -> Some (Named ("F" ^ string_of_int (fkey s)))
  | _ -> Option.map (fun k -> Named k) (lookup names (String.lowercase_ascii s))

let chord mods = function
  | Letter (c, _) -> { mods; key = String.make 1 c }
  | Char s -> { mods = mods land lnot Bit.shift; key = s }
  | Named k -> { mods; key = k }

let key ?(ctrl = false) ?(alt = false) ?(shift = false) ?(meta = false) s =
  let bit on b = if on then b else 0 in
  let mods = bit ctrl Bit.ctrl lor bit alt Bit.alt lor bit shift Bit.shift lor bit meta Bit.meta in
  Option.map (chord mods) (name_of s)

(* ---- Parsing and printing ---- *)

let modifier s =
  lookup
    [ ("mod", Bit.mod_); ("ctrl", Bit.ctrl); ("control", Bit.ctrl); ("alt", Bit.alt); ("option", Bit.alt);
      ("shift", Bit.shift); ("meta", Bit.meta); ("cmd", Bit.meta); ("command", Bit.meta); ("super", Bit.meta) ]
    (String.lowercase_ascii s)

(* "Ctrl-Alt-x" -> (["Ctrl"; "Alt"], "x"). The key itself may be "-". *)
let split_chord p =
  let n = String.length p in
  if n > 2 && String.equal (String.sub p (n - 2) 2) "--" then (String.split_on_char '-' (String.sub p 0 (n - 2)), "-")
  else
    match List.rev (String.split_on_char '-' p) with
    | [ ""; "" ] -> ([], "-")
    | k :: rest -> (List.rev rest, k)
    | [] -> ([], "")

let parse_chord p =
  let mod_names, k = split_chord p in
  let add acc s = Option.bind acc (fun a -> Option.map (( lor ) a) (modifier s)) in
  let others = Bit.(ctrl lor alt lor meta lor mod_) in
  match (List.fold_left add (Some 0) mod_names, name_of k) with
  | Some m, Some (Letter (_, true) as l) when m land others = 0 -> Some (chord (m lor Bit.shift) l)
  | Some m, Some n -> Some (chord m n)
  | _ -> None

let words s =
  String.split_on_char ' ' (String.map (fun c -> if c = '\t' || c = '\r' then ' ' else c) s)
  |> List.filter (fun w -> not (String.equal w ""))

let parse s =
  let cons w acc = Option.bind acc (fun l -> Option.map (fun c -> c :: l) (parse_chord w)) in
  match words s with [] -> None | ws -> List.fold_right cons ws (Some [])

let chord_to_string ?platform c =
  let shifted_letter = c.mods = Bit.shift && is_letter c.key.[0] && String.length c.key = 1 in
  let label bit name = if has c.mods bit && not (shifted_letter && bit = Bit.shift) then [ name ] else [] in
  let mod_name = match platform with None -> "Mod" | Some Mac -> "Cmd" | Some Other -> "Ctrl" in
  let meta_name = match platform with Some Mac -> "Cmd" | _ -> "Meta" in
  let key = if shifted_letter then String.uppercase_ascii c.key else c.key in
  String.concat "-"
    (label Bit.mod_ mod_name @ label Bit.ctrl "Ctrl" @ label Bit.alt "Alt" @ label Bit.shift "Shift"
   @ label Bit.meta meta_name @ [ key ])

let to_string ?platform s = String.concat " " (List.map (chord_to_string ?platform) s)

let resolve p c =
  if not (has c.mods Bit.mod_) then c
  else { c with mods = (c.mods land lnot Bit.mod_) lor (match p with Mac -> Bit.meta | Other -> Bit.ctrl) }

let chord_equal a b = a.mods = b.mods && String.equal a.key b.key

(* [p] equals [s] or begins it. *)
let rec starts p s =
  match (p, s) with [], _ -> true | a :: p, b :: s -> chord_equal a b && starts p s | _ :: _, [] -> false

let equal a b = List.compare_lengths a b = 0 && starts a b

(* ---- Tables ---- *)

type 'a binding = { keys : seq; action : 'a; scope : string }

type 'a t = {
  platform : platform;
  timeout : float;
  name : 'a -> string;
  mutable defaults : 'a binding list;
  mutable overrides : (string * string * seq list) list;  (* scope, name, keys as written *)
  mutable effective : 'a binding list option;  (* defaults with overrides applied; None when stale *)
  mutable typed : seq;
  mutable last : float;
}

let create ?(platform = Other) ?(timeout = 1.0) ~name () =
  { platform; timeout; name; defaults = []; overrides = []; effective = None; typed = []; last = 0. }

let check what s =
  if String.exists (fun c -> c = ' ' || c = '\t' || c = '\n') s || String.equal s "*" then
    invalid_arg ("Keymap: bad " ^ what ^ ": " ^ s)

let named_as t name b = String.equal (t.name b.action) name
let resolved t keys = List.map (resolve t.platform) keys

let bind t ?(scope = "") keys action =
  check "scope" scope;
  (match keys with [] -> invalid_arg "Keymap.bind: no keys" | _ -> ());
  t.defaults <- t.defaults @ [ { keys = resolved t keys; action; scope } ];
  t.effective <- None

let unbind t name =
  t.defaults <- List.filter (fun b -> not (named_as t name b)) t.defaults;
  t.effective <- None

let overridden t b = List.exists (fun (s, n, _) -> String.equal s b.scope && named_as t n b) t.overrides

(* An override's bindings; none until an action of that name is bound. *)
let apply t (scope, name, seqs) =
  match List.find_opt (named_as t name) t.defaults with
  | None -> []
  | Some b -> List.map (fun keys -> { keys = resolved t keys; action = b.action; scope }) seqs

let effective t =
  match t.effective with
  | Some l -> l
  | None ->
      let l = List.filter (fun b -> not (overridden t b)) t.defaults @ List.concat_map (apply t) t.overrides in
      t.effective <- Some l;
      l

let in_scope t s = List.filter (fun b -> String.equal b.scope s) (effective t)
let stack scope = scope @ [ "" ]

(* ---- Feeding keys ---- *)

type 'a outcome = Fired of 'a | Pending | Unbound

(* The innermost scope with a binding that equals or extends [typed] decides. *)
let decide t scope typed =
  let extending s = match List.filter (fun b -> starts typed b.keys) (in_scope t s) with [] -> None | l -> Some l in
  match List.find_map extending (stack scope) with
  | None -> Unbound
  | Some l -> ( match List.find_opt (fun b -> equal b.keys typed) l with Some b -> Fired b.action | None -> Pending)

let feed t ~scope ~now k =
  if now -. t.last > t.timeout then t.typed <- [];
  t.last <- now;
  let typed = t.typed @ [ resolve t.platform k ] in
  let o = decide t scope typed in
  t.typed <- (match o with Pending -> typed | Fired _ | Unbound -> []);
  o

let pending t = t.typed
let cancel t = t.typed <- []

let bindings t ~scope =
  let related a b = starts a.keys b.keys || starts b.keys a.keys in
  let visible shown s = List.filter (fun b -> not (List.exists (related b) shown)) (in_scope t s) in
  List.fold_left (fun shown s -> shown @ visible shown s) [] (stack scope)

type conflict =
  | Same of { scope : string; keys : seq; actions : string * string }
  | Prefix of { scope : string; short : seq * string; long : seq * string }

let conflict t a b =
  let na = t.name a.action and nb = t.name b.action and scope = a.scope in
  if not (String.equal a.scope b.scope) then None
  else if equal a.keys b.keys then
    if String.equal na nb then None else Some (Same { scope; keys = a.keys; actions = (na, nb) })
  else if starts a.keys b.keys then Some (Prefix { scope; short = (a.keys, na); long = (b.keys, nb) })
  else if starts b.keys a.keys then Some (Prefix { scope; short = (b.keys, nb); long = (a.keys, na) })
  else None

let conflicts t =
  let rec pairs = function [] -> [] | b :: rest -> List.filter_map (conflict t b) rest @ pairs rest in
  pairs (effective t)

(* ---- Terminals ---- *)

type tty = { super : bool; disambiguate : bool; alt : bool; modified_special : bool; fkeys : int }

let xterm = { super = false; disambiguate = false; alt = true; modified_special = true; fkeys = 12 }
let kitty = { super = true; disambiguate = true; alt = true; modified_special = true; fkeys = 35 }

(* Without a keyboard protocol, Ctrl plus a character is one control byte:
   letters and a few symbols have one, and some share it with a key. *)
let ctrl_char k ~shift =
  match k with
  | "i" -> Some "Ctrl-i is the same byte as Tab"
  | "m" -> Some "Ctrl-m is the same byte as Enter"
  | "h" -> Some "Ctrl-h is Backspace in many terminals"
  | "[" -> Some "Ctrl-[ is the same byte as Escape"
  | "\\" | "]" | "^" | "_" | "@" -> None
  | _ when String.length k = 1 && is_letter k.[0] -> if shift then Some "Ctrl-Shift-letter arrives as Ctrl-letter" else None
  | _ -> Some "Ctrl with this character sends nothing"

(* Named keys: four are themselves control bytes, which carry no modifiers. *)
let special tty c ~ctrl ~shift =
  match c.key with
  | "Space" -> if shift then Some "Shift-Space arrives as Space" else None
  | "Tab" when shift && not ctrl -> None
  | "Enter" | "Tab" | "Backspace" | "Escape" -> if ctrl || shift then Some (c.key ^ " ignores Ctrl and Shift") else None
  | _ -> if c.mods <> 0 && not tty.modified_special then Some "the terminal reports no modifiers on this key" else None

let chord_unreachable tty c =
  let ctrl = has c.mods Bit.ctrl and shift = has c.mods Bit.shift in
  if has c.mods Bit.meta && not tty.super then Some "Cmd/Super never reaches a terminal application"
  else if fkey c.key > tty.fkeys then Some "the terminal sends no such F-key"
  else if tty.disambiguate then None
  else if has c.mods Bit.alt && not tty.alt then Some "the terminal doesn't send Alt"
  else if List.exists (String.equal c.key) named || fkey c.key > 0 then special tty c ~ctrl ~shift
  else if ctrl then ctrl_char c.key ~shift
  else None

let unreachable tty p s = List.find_map (fun c -> chord_unreachable tty (resolve p c)) s

(* ---- Overrides ---- *)

let same scope name (s, n, _) = String.equal s scope && String.equal n name

(* Change the keys of (scope, name) in place, or add it last. *)
let upsert ov scope name f =
  let change ((s, n, ks) as o) = if same scope name o then (s, n, f ks) else o in
  if List.exists (same scope name) ov then List.map change ov else ov @ [ (scope, name, f []) ]

let override t ?(scope = "") name seqs =
  check "scope" scope;
  check "name" name;
  t.overrides <- upsert t.overrides scope name (fun _ -> seqs);
  t.effective <- None

let lines (scope, name, seqs) =
  let lhs = (if String.equal scope "" then "*" else scope) ^ " " ^ name ^ " =" in
  match seqs with [] -> [ lhs ] | _ -> List.map (fun k -> lhs ^ " " ^ to_string k) seqs

let save t = String.concat "" (List.map (fun l -> l ^ "\n") (List.concat_map lines t.overrides))

(* One line of saved overrides into [ov]. *)
let read_line ov text =
  match words text with
  | [] -> Ok ov
  | w :: _ when w.[0] = '#' -> Ok ov
  | scope :: name :: "=" :: keys -> (
      let scope = if String.equal scope "*" then "" else scope in
      match (keys, parse (String.concat " " keys)) with
      | [], _ -> Ok (upsert ov scope name Fun.id)
      | _, Some k -> Ok (upsert ov scope name (fun ks -> ks @ [ k ]))
      | _, None -> Error ("can't read keys: " ^ String.concat " " keys))
  | _ -> Error "expected: scope action = keys"

let load t text =
  let step (ov, errs) (n, text) =
    match read_line ov text with Ok ov -> (ov, errs) | Error e -> (ov, ("line " ^ string_of_int n ^ ": " ^ e) :: errs)
  in
  let ov, errs = List.fold_left step ([], []) (List.mapi (fun i l -> (i + 1, l)) (String.split_on_char '\n' text)) in
  t.overrides <- ov;
  t.effective <- None;
  List.rev errs
