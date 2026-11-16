type span = Ms | S | Min | H | D | W | Mo
type interval = { count : int; span : span }
type kind = Symbol | Interval | Int | Float | Choice of string array | Text

module Value = struct
  type t =
    | Symbol of string
    | Interval of interval
    | Int of int
    | Float of float
    | Choice of string
    | Text of string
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

(* ---- Intervals ---- *)

let spans = [ ("ms", Ms); ("s", S); ("m", Min); ("h", H); ("d", D); ("w", W); ("M", Mo) ]
let common_intervals = [ "1s"; "5s"; "15s"; "1m"; "5m"; "15m"; "30m"; "1h"; "4h"; "1d"; "1w"; "1M" ]
let is_digit c = c >= '0' && c <= '9'

let interval_of_string s =
  let d = ref 0 in
  while !d < String.length s && is_digit s.[!d] do incr d done;
  let suffix = String.sub s !d (String.length s - !d) in
  match List.find_map (fun (u, span) -> if String.equal u suffix then Some span else None) spans with
  | Some span when !d > 0 && !d <= 9 && int_of_string (String.sub s 0 !d) > 0 ->
      Some { count = int_of_string (String.sub s 0 !d); span }
  | _ -> None

(* ---- The registry ---- *)

type entry = { cmd : t; mutable used : int  (* the clock when it last ran *) }

(* A list, oldest first: there are hundreds of commands at most, and
   Hashtbl links polymorphic compare into the JS bundle. *)
type registry = {
  mutable entries : entry list;
  mutable clock : int;
  keymap : string Keymap.t option;
  symbols : (string -> limit:int -> string array) option;
  fz : Fuzzy.t;
}

let create ?keymap ?symbols () = { entries = []; clock = 0; keymap; symbols; fz = Fuzzy.create () }
let find r name = List.find_opt (fun e -> String.equal e.cmd.name name) r.entries
let is_space c = c = ' ' || c = '\t'

let unregister r name =
  r.entries <- List.filter (fun e -> not (String.equal e.cmd.name name)) r.entries;
  Option.iter (fun km -> Keymap.unbind km name) r.keymap

let register r (c : t) =
  if String.equal c.name "" || String.exists is_space c.name then invalid_arg ("Command.register: " ^ c.name);
  unregister r c.name;
  r.entries <- r.entries @ [ { cmd = c; used = 0 } ];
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
  | Some (e, ni) when List.length ws - 1 = ni ->
      { found = Some e; args = []; completing = Name (if ni = 1 then Some (List.hd ws).text else None); typing = last ws }
  | Some (e, ni) ->
      let args = arg_words s e.cmd ni ws in
      let p = List.length args - 1 in
      let completing = match List.nth_opt e.cmd.args p with Some a -> Arg (p, a) | None -> Nothing in
      { found = Some e; args; completing; typing = last args }

let parse r s =
  let l = read r s in
  { command = Option.map (fun e -> e.cmd) l.found; completing = l.completing; start = l.typing.at; prefix = l.typing.text }

(* ---- Completion ---- *)

type candidate = { text : string; label : string; hits : int array; keys : Keymap.seq list }

(* Score with the current query, keeping the positions before the next. *)
let scored fz text =
  let s = Fuzzy.score fz text in
  (s, { text; label = text; hits = (if s > 0 then Fuzzy.positions fz else [||]); keys = [] })

let values fz typed vs =
  Fuzzy.set_query fz typed;
  let matches = List.filter (fun (s, _) -> s > 0) (List.map (scored fz) vs) in
  List.map snd (List.stable_sort (fun (a, _) (b, _) -> Int.compare b a) matches)

(* The caller ranks symbols; this only highlights them. *)
let symbols r typed limit =
  match r.symbols with
  | None -> []
  | Some f ->
      Fuzzy.set_query r.fz typed;
      List.map (fun s -> snd (scored r.fz s)) (Array.to_list (f typed ~limit))

let keys_of r scope name =
  match r.keymap with
  | None -> []
  | Some km ->
      List.filter_map
        (fun (b : string Keymap.binding) -> if String.equal b.action name then Some b.keys else None)
        (Keymap.bindings km ~scope)

(* Scored by the better of name and title, and labelled with that one. *)
let command_candidate r scope e =
  let sn, by_name = scored r.fz e.cmd.name in
  let st, by_title = scored r.fz e.cmd.title in
  let s, c = if st >= sn then (st, by_title) else (sn, by_name) in
  (s, e.used, { c with text = e.cmd.name; keys = keys_of r scope e.cmd.name })

let rank (s1, u1, a) (s2, u2, b) =
  if s1 <> s2 then Int.compare s2 s1 else if u1 <> u2 then Int.compare u2 u1 else String.compare a.label b.label

let commands r ~scope ~subject typed =
  Fuzzy.set_query r.fz typed;
  List.filter (fun e -> (not subject) || symbol_first e.cmd) r.entries
  |> List.map (command_candidate r scope)
  |> List.filter (fun (s, _, _) -> s > 0)
  |> List.sort rank
  |> List.map (fun (_, _, c) -> c)

let candidates r scope limit (p : parsed) =
  match p.completing with
  | Name None when String.equal p.prefix "" -> commands r ~scope ~subject:false ""
  | Name None -> commands r ~scope ~subject:false p.prefix @ symbols r p.prefix limit
  | Name (Some _) -> commands r ~scope ~subject:true p.prefix
  | Arg (_, { kind = Symbol; _ }) -> symbols r p.prefix limit
  | Arg (_, { kind = Interval; _ }) -> values r.fz p.prefix common_intervals
  | Arg (_, { kind = Choice cs; _ }) -> values r.fz p.prefix (Array.to_list cs)
  | Arg (_, { kind = Int | Float | Text; _ }) | Nothing -> []

let complete ?(limit = 20) ?(scope = []) r s =
  let p = parse r s in
  (p, Array.of_list (List.filteri (fun i _ -> i < limit) (candidates r scope limit p)))

(* ---- Running ---- *)

let convert (a : arg) w : (Value.t, string) result =
  let need what = function Some v -> Ok v | None -> Error (a.name ^ ": " ^ w ^ " is not " ^ what) in
  let same c = String.equal (String.lowercase_ascii c) (String.lowercase_ascii w) in
  match a.kind with
  | Symbol -> Ok (Value.Symbol w)
  | Text -> Ok (Value.Text w)
  | Interval -> need "an interval" (Option.map (fun i -> Value.Interval i) (interval_of_string w))
  | Int -> need "an integer" (Option.map (fun i -> Value.Int i) (int_of_string_opt w))
  | Float -> need "a number" (Option.map (fun f -> Value.Float f) (float_of_string_opt w))
  | Choice cs -> need ("one of " ^ String.concat ", " (Array.to_list cs)) (Option.map (fun c -> Value.Choice c) (Array.find_opt same cs))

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
