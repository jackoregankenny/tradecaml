type platform = Mac | Other
type chord = { mods : int; key : string }
type seq = chord list

module Mods = struct
  let ctrl = 1
  let alt = 2
  let shift = 4
  let meta = 8
  let mod_ = 16
end

let has m bit = m land bit <> 0

(* ---- Key names ---- *)

let named =
  [ "Enter"; "Escape"; "Tab"; "Backspace"; "Delete"; "Insert"; "Home"; "End"; "PageUp"; "PageDown";
    "ArrowUp"; "ArrowDown"; "ArrowLeft"; "ArrowRight"; "Space" ]

let aliases =
  [ ("return", "Enter"); ("esc", "Escape"); ("del", "Delete"); ("ins", "Insert"); ("pgup", "PageUp");
    ("pgdn", "PageDown"); ("pagedn", "PageDown"); ("up", "ArrowUp"); ("down", "ArrowDown");
    ("left", "ArrowLeft"); ("right", "ArrowRight"); ("spacebar", "Space"); ("bs", "Backspace") ]

let is_digit c = c >= '0' && c <= '9'

(* "F8" -> 8, anything else 0. *)
let fkey s =
  let n = String.length s in
  if n < 2 || n > 3 || (s.[0] <> 'F' && s.[0] <> 'f') then 0
  else if not (is_digit s.[1] && (n = 2 || is_digit s.[2])) then 0
  else begin
    let k = int_of_string (String.sub s 1 (n - 1)) in
    if k >= 1 && k <= 35 && s.[1] <> '0' then k else 0
  end

type norm = Char of string * bool (* upper-case letter *) | Named of string

let norm_key s =
  let n = String.length s in
  if n = 0 then None
  else if n = 1 then begin
    let c = s.[0] in
    if c = ' ' then Some (Named "Space")
    else if c >= 'A' && c <= 'Z' then Some (Char (String.make 1 (Char.lowercase_ascii c), true))
    else if Char.code c < 33 || Char.code c >= 127 then None
    else Some (Char (s, false))
  end
  else begin
    let d = String.get_utf_8_uchar s 0 in
    if Uchar.utf_decode_is_valid d && Uchar.utf_decode_length d = n then Some (Char (s, false))
    else begin
      let f = fkey s in
      if f > 0 then Some (Named ("F" ^ string_of_int f))
      else begin
        let l = String.lowercase_ascii s in
        match List.find_opt (fun k -> String.equal (String.lowercase_ascii k) l) named with
        | Some k -> Some (Named k)
        | None -> (
            match List.find_opt (fun (a, _) -> String.equal a l) aliases with
            | Some (_, k) -> Some (Named k)
            | None -> None)
      end
    end
  end

let is_letter k = String.length k = 1 && k.[0] >= 'a' && k.[0] <= 'z'

let key ?(ctrl = false) ?(alt = false) ?(shift = false) ?(meta = false) s =
  let mods =
    (if ctrl then Mods.ctrl else 0) lor (if alt then Mods.alt else 0) lor (if meta then Mods.meta else 0)
  in
  match norm_key s with
  | None -> None
  | Some (Named k) -> Some { mods = (if shift then mods lor Mods.shift else mods); key = k }
  | Some (Char (k, _)) when is_letter k -> Some { mods = (if shift then mods lor Mods.shift else mods); key = k }
  | Some (Char (k, _)) -> Some { mods; key = k }

(* ---- Parsing and printing ---- *)

let modifier s =
  match String.lowercase_ascii s with
  | "mod" -> Some Mods.mod_
  | "ctrl" | "control" -> Some Mods.ctrl
  | "alt" | "option" | "opt" -> Some Mods.alt
  | "shift" -> Some Mods.shift
  | "meta" | "cmd" | "command" | "super" -> Some Mods.meta
  | _ -> None

let parse_chord p =
  let n = String.length p in
  if n = 0 then None
  else begin
    (* The key is after the last '-', unless the key is '-' itself. *)
    let mods_part, k =
      if String.equal p "-" then ("", "-")
      else if n >= 2 && p.[n - 1] = '-' && p.[n - 2] = '-' then (String.sub p 0 (n - 2), "-")
      else
        match String.rindex_opt p '-' with
        | Some i when i < n - 1 -> (String.sub p 0 i, String.sub p (i + 1) (n - i - 1))
        | Some _ -> ("", "")
        | None -> ("", p)
    in
    let mods =
      if String.equal mods_part "" then Some 0
      else
        List.fold_left
          (fun acc s -> match (acc, modifier s) with Some a, Some m -> Some (a lor m) | _ -> None)
          (Some 0) (String.split_on_char '-' mods_part)
    in
    match (mods, norm_key k) with
    | None, _ | _, None -> None
    | Some m, Some (Named k) -> Some { mods = m; key = k }
    | Some m, Some (Char (k, upper)) when is_letter k ->
        let others = m land (Mods.ctrl lor Mods.alt lor Mods.meta lor Mods.mod_) <> 0 in
        Some { mods = (if upper && not others then m lor Mods.shift else m); key = k }
    | Some m, Some (Char (k, _)) -> Some { mods = m land lnot Mods.shift; key = k }
  end

let parse s =
  let parts = List.filter (fun p -> not (String.equal p "")) (String.split_on_char ' ' s) in
  match parts with
  | [] -> None
  | _ ->
    List.fold_right
      (fun p acc -> match (acc, parse_chord p) with Some l, Some c -> Some (c :: l) | _ -> None)
      parts (Some [])

let parse_exn s = match parse s with Some k -> k | None -> invalid_arg ("Keymap.parse: " ^ s)

let chord_to_string ?platform c =
  let b = Buffer.create 16 in
  let add s = Buffer.add_string b s; Buffer.add_char b '-' in
  let m = c.mods in
  let letter = is_letter c.key in
  let shift_only = letter && m = Mods.shift in
  if has m Mods.mod_ then
    add (match platform with None -> "Mod" | Some Mac -> "Cmd" | Some Other -> "Ctrl");
  if has m Mods.ctrl then add "Ctrl";
  if has m Mods.alt then add "Alt";
  if has m Mods.shift && not shift_only then add "Shift";
  if has m Mods.meta then add (match platform with Some Mac -> "Cmd" | _ -> "Meta");
  Buffer.add_string b (if shift_only then String.uppercase_ascii c.key else c.key);
  Buffer.contents b

let to_string ?platform s = String.concat " " (List.map (chord_to_string ?platform) s)

let resolve p c =
  if has c.mods Mods.mod_ then
    let m = c.mods land lnot Mods.mod_ in
    { c with mods = m lor (match p with Mac -> Mods.meta | Other -> Mods.ctrl) }
  else c

let chord_equal a b = a.mods = b.mods && String.equal a.key b.key
let equal a b = List.length a = List.length b && List.for_all2 chord_equal a b

(* [p] is a prefix of [e] (or equal). *)
let starts (p : chord array) (e : chord array) =
  let n = Array.length p in
  if Array.length e < n then false
  else begin
    let ok = ref true and i = ref 0 in
    while !ok && !i < n do
      if not (chord_equal p.(!i) e.(!i)) then ok := false;
      incr i
    done;
    !ok
  end

(* ---- Tables ---- *)

type 'a binding = { keys : seq; action : 'a; scope : string }
type 'a entry = { rk : chord array; b : 'a binding }

type 'a t = {
  platform : platform;
  timeout : float;
  name : 'a -> string;
  mutable defaults : 'a binding list;  (* newest first *)
  mutable ov : (string * string * seq list) list;  (* newest first *)
  mutable table : (string * 'a entry list) list;  (* by scope; scopes are few. No Hashtbl: it
                                                    links polymorphic compare into the JS bundle. *)
  mutable dirty : bool;
  mutable prefix : chord list;  (* resolved, newest first *)
  mutable last : float;
}

let create ?(platform = Other) ?(timeout = 1.0) ~name () =
  { platform; timeout; name; defaults = []; ov = []; table = []; dirty = true; prefix = []; last = 0. }

let has_space s = String.exists (fun c -> c = ' ' || c = '\t' || c = '\n' || c = '\r') s

let check_word what s =
  if has_space s || (String.equal what "name" && String.equal s "") then
    invalid_arg ("Keymap: " ^ what ^ " with whitespace: " ^ s)

let bind t ?(scope = "") keys action =
  (match keys with [] -> invalid_arg "Keymap.bind: no keys" | _ -> ());
  check_word "scope" scope;
  t.defaults <- { keys; action; scope } :: t.defaults;
  t.dirty <- true

let unbind t nm =
  t.defaults <- List.filter (fun b -> not (String.equal (t.name b.action) nm)) t.defaults;
  t.dirty <- true

let find_ov t scope nm =
  List.find_opt (fun (s, n, _) -> String.equal s scope && String.equal n nm) t.ov

let rebuild t =
  let table = ref [] in
  let add scope keys action =
    let e = { rk = Array.of_list (List.map (resolve t.platform) keys); b = { keys; action; scope } } in
    match List.find_opt (fun (s, _) -> String.equal s scope) !table with
    | Some _ -> table := List.map (fun ((s, l) as x) -> if String.equal s scope then (s, e :: l) else x) !table
    | None -> table := (scope, [ e ]) :: !table
  in
  List.iter
    (fun b -> match find_ov t b.scope (t.name b.action) with None -> add b.scope b.keys b.action | Some _ -> ())
    (List.rev t.defaults);
  List.iter
    (fun (scope, nm, seqs) ->
      match List.find_opt (fun b -> String.equal (t.name b.action) nm) t.defaults with
      | Some b -> List.iter (fun k -> add scope k b.action) seqs
      | None -> ())
    (List.rev t.ov);
  t.table <- List.map (fun (s, l) -> (s, List.rev l)) !table;
  t.dirty <- false

let entries t scope =
  if t.dirty then rebuild t;
  match List.find_opt (fun (s, _) -> String.equal s scope) t.table with Some (_, l) -> l | None -> []

let stack scope = if List.exists (String.equal "") scope then scope else scope @ [ "" ]

(* ---- Feeding keys ---- *)

type 'a outcome = Fired of 'a | Pending | Unbound

let feed t ~scope ~now k =
  (match t.prefix with _ :: _ when now -. t.last > t.timeout -> t.prefix <- [] | _ -> ());
  let k = resolve t.platform k in
  let p = Array.of_list (List.rev (k :: t.prefix)) in
  let n = Array.length p in
  let rec go = function
    | [] -> t.prefix <- []; Unbound
    | s :: rest -> (
        let es = List.filter (fun e -> starts p e.rk) (entries t s) in
        match List.find_opt (fun e -> Array.length e.rk = n) es with
        | Some e -> t.prefix <- []; Fired e.b.action
        | None -> (
            match es with
            | [] -> go rest
            | _ ->
                t.prefix <- k :: t.prefix;
                t.last <- now;
                Pending))
  in
  go (stack scope)

let pending t = List.rev t.prefix
let cancel t = t.prefix <- []

let related a b = starts a b || starts b a

let bindings t ~scope =
  let _, acc =
    List.fold_left
      (fun (outer, acc) s ->
        let es = entries t s in
        let visible = List.filter (fun e -> not (List.exists (fun o -> related o.rk e.rk) outer)) es in
        (outer @ visible, List.rev_append visible acc))
      ([], []) (stack scope)
  in
  List.rev_map (fun e -> e.b) acc

let keys_for t ~scope nm =
  List.filter_map (fun b -> if String.equal (t.name b.action) nm then Some b.keys else None) (bindings t ~scope)

type conflict =
  | Same of { scope : string; keys : seq; actions : string * string }
  | Prefix of { scope : string; short : seq * string; long : seq * string }

let conflicts t =
  if t.dirty then rebuild t;
  let scopes = List.sort String.compare (List.map fst t.table) in
  List.concat_map
    (fun s ->
      let es = Array.of_list (entries t s) in
      let out = ref [] in
      for i = 0 to Array.length es - 1 do
        for j = i + 1 to Array.length es - 1 do
          let a = es.(i) and b = es.(j) in
          let na = t.name a.b.action and nb = t.name b.b.action in
          let la = Array.length a.rk and lb = Array.length b.rk in
          if la = lb && starts a.rk b.rk then begin
            if not (String.equal na nb) then out := Same { scope = s; keys = a.b.keys; actions = (na, nb) } :: !out
          end
          else if la < lb && starts a.rk b.rk then
            out := Prefix { scope = s; short = (a.b.keys, na); long = (b.b.keys, nb) } :: !out
          else if lb < la && starts b.rk a.rk then
            out := Prefix { scope = s; short = (b.b.keys, nb); long = (a.b.keys, na) } :: !out
        done
      done;
      List.rev !out)
    scopes

(* ---- Terminals ---- *)

type tty = { super : bool; disambiguate : bool; alt : bool; modified_special : bool; fkeys : int }

let xterm = { super = false; disambiguate = false; alt = true; modified_special = true; fkeys = 12 }
let vt100 = { super = false; disambiguate = false; alt = true; modified_special = false; fkeys = 4 }
let kitty = { super = true; disambiguate = true; alt = true; modified_special = true; fkeys = 35 }

let chord_unreachable (tty : tty) c =
  let m = c.mods in
  let ctrl = has m Mods.ctrl and alt = has m Mods.alt and shift = has m Mods.shift in
  let f = fkey c.key in
  let here = chord_to_string c in
  if has m Mods.meta && not tty.super then Some (here ^ ": Cmd/Super never reaches a terminal application")
  else if f > tty.fkeys then Some (here ^ ": this terminal sends no F" ^ string_of_int f)
  else if tty.disambiguate then None
  else if alt && not tty.alt then Some (here ^ ": this terminal doesn't send Alt")
  else
    match c.key with
    | "Enter" | "Tab" | "Backspace" | "Escape" ->
        if ctrl || (shift && not (String.equal c.key "Tab")) then
          Some (here ^ ": arrives as " ^ (if alt then "Alt-" else "") ^ c.key)
        else None
    | "Space" ->
        if shift then Some (here ^ ": arrives as " ^ (if ctrl then "Ctrl-" else "") ^ "Space") else None
    | k when String.length k = 1 || (fkey k = 0 && not (List.exists (String.equal k) named)) ->
        if not ctrl then None
        else if is_letter k then begin
          if shift then Some (here ^ ": arrives as Ctrl-" ^ k)
          else
            match k with
            | "i" -> Some (here ^ ": the same byte as Tab")
            | "m" -> Some (here ^ ": the same byte as Enter")
            | "h" -> Some (here ^ ": the same byte as Backspace in many terminals")
            | _ -> None
        end
        else begin
          match k with
          | "[" -> Some (here ^ ": the same byte as Escape")
          | "\\" | "]" | "^" | "_" | "@" -> None
          | _ -> Some (here ^ ": Ctrl with this key sends no control code")
        end
    | _ ->
        if (ctrl || shift || alt) && not tty.modified_special then
          Some (here ^ ": this terminal doesn't report modifiers on " ^ c.key)
        else None

let unreachable tty platform s =
  List.fold_left
    (fun acc c -> match acc with Some _ -> acc | None -> chord_unreachable tty (resolve platform c))
    None s

let unreachable_bindings t tty =
  if t.dirty then rebuild t;
  let scopes = List.sort String.compare (List.map fst t.table) in
  List.concat_map
    (fun s ->
      List.filter_map
        (fun e -> match unreachable tty t.platform e.b.keys with Some why -> Some (e.b, why) | None -> None)
        (entries t s))
    scopes

(* ---- Overrides ---- *)

let override t ?(scope = "") nm seqs =
  check_word "scope" scope;
  check_word "name" nm;
  if String.equal scope "*" then invalid_arg "Keymap.override: scope \"*\" is reserved";
  t.ov <- (scope, nm, seqs) :: List.filter (fun (s, n, _) -> not (String.equal s scope && String.equal n nm)) t.ov;
  t.dirty <- true

let reset t ?(scope = "") nm =
  t.ov <- List.filter (fun (s, n, _) -> not (String.equal s scope && String.equal n nm)) t.ov;
  t.dirty <- true

let save t =
  let b = Buffer.create 256 in
  Buffer.add_string b "# scope action = keys (one line per sequence; nothing after = unbinds)\n";
  let line sc nm k =
    Buffer.add_string b sc;
    Buffer.add_char b ' ';
    Buffer.add_string b nm;
    Buffer.add_string b " =";
    if not (String.equal k "") then (Buffer.add_char b ' '; Buffer.add_string b k);
    Buffer.add_char b '\n'
  in
  List.iter
    (fun (scope, nm, seqs) ->
      let sc = if String.equal scope "" then "*" else scope in
      match seqs with [] -> line sc nm "" | _ -> List.iter (fun k -> line sc nm (to_string k)) seqs)
    (List.rev t.ov);
  Buffer.contents b

let is_blank c = c = ' ' || c = '\t' || c = '\r'

(* The next whitespace-separated word of [s] from [i]: (start, stop). *)
let word s i =
  let n = String.length s in
  let i = ref i in
  while !i < n && is_blank s.[!i] do incr i done;
  let j = ref !i in
  while !j < n && not (is_blank s.[!j]) do incr j done;
  (!i, !j)

let load t text =
  let errors = ref [] and ov = ref [] in
  List.iteri
    (fun ln line ->
      let err msg = errors := ("line " ^ string_of_int (ln + 1) ^ ": " ^ msg) :: !errors in
      let line = String.trim line in
      if not (String.equal line "" || line.[0] = '#') then begin
        let a, b = word line 0 in
        let c, d = word line b in
        let e, f = word line d in
        if b = a || d = c || not (String.equal (String.sub line e (f - e)) "=") then err "expected: scope action = keys"
        else begin
          let scope = String.sub line a (b - a) and nm = String.sub line c (d - c) in
          let scope = if String.equal scope "*" then "" else scope in
          let rhs = String.trim (String.sub line f (String.length line - f)) in
          let add k =
            match List.find_opt (fun (s, n, _) -> String.equal s scope && String.equal n nm) !ov with
            | Some _ ->
                ov :=
                  List.map
                    (fun ((s, n, ks) as o) -> if String.equal s scope && String.equal n nm then (s, n, ks @ k) else o)
                    !ov
            | None -> ov := (scope, nm, k) :: !ov
          in
          if String.equal rhs "" then add []
          else match parse rhs with Some k -> add [ k ] | None -> err ("can't read keys: " ^ rhs)
        end
      end)
    (String.split_on_char '\n' text);
  (* [!ov] is newest first, as [t.ov] is. *)
  t.ov <- !ov;
  t.dirty <- true;
  List.rev !errors
