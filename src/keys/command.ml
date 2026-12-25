type kind =
  | Symbol
  | Int
  | Float
  | Choice of string array
  | Text
  | Word of { what : string; values : string list; valid : string -> bool }

module Value = struct
  type t = Symbol of string | Int of int | Float of float | Choice of string | Text of string | Word of string
end

type arg = { name : string; kind : kind; default : Value.t option }

type t = {
  name : string;
  title : string;
  args : arg list;
  chords : Keymap.seq list;
  scope : string;
  run : Value.t list -> unit;
}

let make ?title ?(args = []) ?(chords = []) ?(scope = "") name run =
  { name; title = Option.value title ~default:name; args; chords; scope; run }

(* ---- The registry ---- *)

type entry = { cmd : t; mutable used : int  (* the clock when it last ran *) }

(* A list, newest first: there are thousands of commands at most, and
   Hashtbl links polymorphic compare into the JS bundle. *)
type registry = {
  mutable entries : entry list;
  mutable clock : int;
  keymap : Keymap.t option;
  symbols : (string -> limit:int -> string array) option;
  fz : Fuzzy.t;
}

let create ?keymap ?symbols () = { entries = []; clock = 0; keymap; symbols; fz = Fuzzy.create () }
let find r name = List.find_opt (fun e -> String.equal e.cmd.name name) r.entries
let is_space c = c = ' ' || c = '\t'

let unregister r name =
  if Option.is_some (find r name) then begin
    r.entries <- List.filter (fun e -> not (String.equal e.cmd.name name)) r.entries;
    Option.iter (fun km -> Keymap.unbind km name) r.keymap
  end

let register r (c : t) =
  let whitespace = function ' ' | '\t' | '\r' | '\n' | '\011' | '\012' -> true | _ -> false in
  if String.equal c.name "" || String.exists whitespace c.name then invalid_arg ("Command.register: " ^ c.name);
  (* Validate the whole replacement before removing any existing keys. *)
  if List.exists List.is_empty c.chords
     || (not (List.is_empty c.chords) && (String.equal c.scope "*" || String.exists whitespace c.scope))
  then invalid_arg "Command.register: invalid binding";
  let used = match find r c.name with Some e -> e.used | None -> 0 in
  unregister r c.name;
  r.entries <- { cmd = c; used } :: r.entries;
  Option.iter (fun km -> List.iter (fun k -> Keymap.bind km ~scope:c.scope k c.name) c.chords) r.keymap

(* ---- Reading a line ---- *)

type completing = Name of string option | Arg of int * arg | Nothing
type parsed = { command : t option; completing : completing; start : int; prefix : string }
type word = { at : int; text : string }

let rec word_end s i = if i < String.length s && not (is_space s.[i]) then word_end s (i + 1) else i

(* The words and their offsets. After a trailing space (or in an empty
   line) an empty word follows, so the word being typed is always last. *)
let typed_words s =
  let n = String.length s in
  let rec go i acc =
    if i >= n then List.rev acc
    else if is_space s.[i] then go (i + 1) acc
    else
      let j = word_end s i in
      go j ({ at = i; text = String.sub s i (j - i) } :: acc)
  in
  let ws = go 0 [] in
  if n = 0 || is_space s.[n - 1] then ws @ [ { at = n; text = "" } ] else ws

let symbol_first (c : t) = match c.args with { kind = Symbol; _ } :: _ -> true | _ -> false

(* The command and its name's position: first, or second after a symbol. *)
let locate r ws =
  match ws with
  | [] -> None
  | w :: rest -> (
      match (find r w.text, rest) with
      | Some e, _ -> Some (e, 0)
      | None, w2 :: _ -> ( match find r w2.text with Some e when symbol_first e.cmd -> Some (e, 1) | _ -> None)
      | None, [] -> None)

let rest_of s w =
  let n = ref (String.length s) in
  while !n > w.at && is_space s.[!n - 1] do decr n done;
  { w with text = String.sub s w.at (!n - w.at) }

(* Every word but the name; a final Text argument takes the rest of the line. *)
let arg_words s (c : t) ni ws =
  let ws = List.filteri (fun i _ -> i <> ni) ws and n = List.length c.args in
  match List.rev c.args with
  | { kind = Text; _ } :: _ when List.length ws >= n -> List.filteri (fun i _ -> i < n - 1) ws @ [ rest_of s (List.nth ws (n - 1)) ]
  | _ -> ws

let last l = List.nth l (List.length l - 1)

type line = { found : entry option; args : word list; completing : completing; typing : word }

let read r s =
  let ws = typed_words s in
  match locate r ws with
  | None ->
      let completing = match ws with [ _ ] -> Name None | [ w; _ ] -> Name (Some w.text) | _ -> Nothing in
      { found = None; args = []; completing; typing = last ws }
  | Some (e, ni) ->
      let args = arg_words s e.cmd ni ws and on_name = List.length ws - 1 = ni in
      let p = List.length args - 1 in
      let completing =
        if on_name then Name (if ni = 1 then Some (List.hd ws).text else None)
        else match List.nth_opt e.cmd.args p with Some a -> Arg (p, a) | None -> Nothing
      in
      { found = Some e; args; completing; typing = last (if on_name then ws else args) }

let parse r s =
  let l = read r s in
  { command = Option.map (fun e -> e.cmd) l.found; completing = l.completing; start = l.typing.at; prefix = l.typing.text }

(* ---- Completion ---- *)

type value_hit = { text : string; hits : int array }
type command_hit = { command : t; name_hits : int array; title_hits : int array; keys : Keymap.seq list }
type completion = { line : parsed; commands : command_hit array; values : value_hit array }

let take n l = Array.of_list (List.filteri (fun i _ -> i < n) l)
let hits fz text = if Fuzzy.score fz text > 0 then Fuzzy.positions fz else [||]

(* Matched characters in the case typed: a tie-break, so 1M beats 1m for "1M". *)
let same_case typed text hits =
  let n = ref 0 in
  Array.iteri (fun i p -> if Char.equal typed.[i] text.[p] then incr n) hits;
  !n

let value_hit fz typed text =
  match Fuzzy.score fz text with
  | 0 -> None
  | s ->
      let hits = Fuzzy.positions fz in
      Some ((s, same_case typed text hits), { text; hits })

let values fz typed limit vs =
  Fuzzy.set_query fz typed;
  let better ((s1, c1), _) ((s2, c2), _) = if s1 <> s2 then Int.compare s2 s1 else Int.compare c2 c1 in
  take limit (List.map snd (List.stable_sort better (List.filter_map (value_hit fz typed) vs)))

(* The caller ranks symbols; this only highlights them. *)
let symbols r typed limit =
  match r.symbols with
  | None -> [||]
  | Some _ when limit <= 0 -> [||]
  | Some f ->
      (* The callback can itself search this registry, reusing [r.fz]. *)
      let candidates = f typed ~limit in
      Fuzzy.set_query r.fz typed;
      Array.init (Int.min limit (Array.length candidates)) (fun i ->
          let text = candidates.(i) in
          { text; hits = hits r.fz text })

(* Commands are scored first and only the winners decorated: positions and
   keys cost more than a score, and the keymap is read once. *)
let score fz e = Int.max (Fuzzy.score fz e.cmd.name) (Fuzzy.score fz e.cmd.title)

let rank (s1, a) (s2, b) =
  if s1 <> s2 then Int.compare s2 s1 else if a.used <> b.used then Int.compare b.used a.used else String.compare a.cmd.name b.cmd.name

let keys_of bound name =
  List.filter_map (fun (b : Keymap.binding) -> if String.equal b.action name then Some b.keys else None) bound

let decorate r bound e =
  { command = e.cmd; name_hits = hits r.fz e.cmd.name; title_hits = hits r.fz e.cmd.title; keys = keys_of bound e.cmd.name }

let commands r scope ~subject limit typed =
  Fuzzy.set_query r.fz typed;
  let scored e = if subject && not (symbol_first e.cmd) then None else match score r.fz e with 0 -> None | s -> Some (s, e) in
  let winners = take limit (List.sort rank (List.filter_map scored r.entries)) in
  let bound = match r.keymap with Some km -> Keymap.bindings km ~scope | None -> [] in
  Array.map (fun (_, e) -> decorate r bound e) winners

let search ?(limit = 20) ?(scope = []) r s = commands r scope ~subject:false limit (String.trim s)

let arg_values r (a : arg) typed limit =
  match a.kind with
  | Symbol -> symbols r typed limit
  | Choice cs -> values r.fz typed limit (Array.to_list cs)
  | Word w -> values r.fz typed limit w.values
  | Int | Float | Text -> [||]

let complete ?(limit = 20) ?(scope = []) r s =
  let line = parse r s in
  let typed = line.prefix in
  let commands, values =
    match line.completing with
    | Name None -> (commands r scope ~subject:false limit typed, if String.equal typed "" then [||] else symbols r typed limit)
    | Name (Some _) -> (commands r scope ~subject:true limit typed, [||])
    | Arg (_, a) -> ([||], arg_values r a typed limit)
    | Nothing -> ([||], [||])
  in
  { line; commands; values }

(* ---- Running ---- *)

(* Plain decimal only: int_of_string also reads 0x10 and 1_000, and
   float_of_string nan and inf. *)
let plain extra w =
  let n = String.length w in
  let body = if n > 1 && (w.[0] = '-' || w.[0] = '+') then String.sub w 1 (n - 1) else w in
  let digit c = c >= '0' && c <= '9' in
  String.exists digit body && String.for_all (fun c -> digit c || String.contains extra c) body

let int_of w = if plain "" w then int_of_string_opt w else None
let finite f = if Float.is_finite f then Some f else None
let float_of w = if plain ".eE-+" w then Option.bind (float_of_string_opt w) finite else None

let convert (a : arg) w : (Value.t, string) result =
  let need what = function Some v -> Ok v | None -> Error (a.name ^ ": " ^ w ^ " is not " ^ what) in
  let same c = String.equal (String.lowercase_ascii c) (String.lowercase_ascii w) in
  match a.kind with
  | Symbol -> Ok (Value.Symbol w)
  | Text -> Ok (Value.Text w)
  | Int -> need "an integer" (Option.map (fun i -> Value.Int i) (int_of w))
  | Float -> need "a number" (Option.map (fun f -> Value.Float f) (float_of w))
  | Choice cs ->
      let choice = if Array.exists (String.equal w) cs then Some w else Array.find_opt same cs in
      need ("one of " ^ String.concat ", " (Array.to_list cs)) (Option.map (fun c -> Value.Choice c) choice)
  | Word k -> need k.what (if k.valid w then Some (Value.Word w) else None)

(* One value per argument: from its word, or its default. *)
let rec arguments (c : t) args ws =
  let cons v rest = Result.map (List.cons v) rest in
  match (args, ws) with
  | [], [] -> Ok []
  | [], w :: _ -> Error (c.name ^ ": unexpected " ^ w)
  | a :: args, w :: ws -> Result.bind (convert a w) (fun v -> cons v (arguments c args ws))
  | { default = Some v; _ } :: args, [] -> cons v (arguments c args [])
  | a :: _, [] -> Error (c.name ^ ": missing " ^ a.name)

let run r e ws =
  match arguments e.cmd e.cmd.args ws with
  | Error _ as err -> err
  | Ok vs ->
      r.clock <- r.clock + 1;
      e.used <- r.clock;
      Ok (e.cmd.run vs)

let exec r s =
  let l = read r s in
  let words = List.filter_map (fun (w : word) -> if String.equal w.text "" then None else Some w.text) l.args in
  match l.found with Some e -> run r e words | None -> Error ("unknown command: " ^ String.trim s)

let invoke r name = match find r name with Some e -> run r e [] | None -> Error ("unknown command: " ^ name)
