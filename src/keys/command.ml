type span = Ms | S | Min | H | D | W | Mo
type interval = { count : int; span : span }

let is_digit c = c >= '0' && c <= '9'

let interval_of_string s =
  let n = String.length s in
  let i = ref 0 in
  while !i < n && is_digit s.[!i] do incr i done;
  if !i = 0 || !i > 9 then None
  else begin
    let count = int_of_string (String.sub s 0 !i) in
    let span =
      match String.sub s !i (n - !i) with
      | "ms" -> Some Ms
      | "s" -> Some S
      | "m" -> Some Min
      | "h" | "H" -> Some H
      | "d" | "D" -> Some D
      | "w" | "W" -> Some W
      | "M" -> Some Mo
      | _ -> None
    in
    match span with Some span when count > 0 -> Some { count; span } | _ -> None
  end

let interval_to_string { count; span } =
  string_of_int count ^ match span with Ms -> "ms" | S -> "s" | Min -> "m" | H -> "h" | D -> "d" | W -> "w" | Mo -> "M"

let common_intervals = [| "1s"; "5s"; "15s"; "1m"; "5m"; "15m"; "30m"; "1h"; "4h"; "1d"; "1w"; "1M" |]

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

let arg ?default name kind = { name; kind; default }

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

type entry = { cmd : t; mutable used : int }

(* A list, newest first: a registry holds hundreds of commands at most, and
   Hashtbl would link polymorphic compare into the JS bundle. *)
type registry = {
  mutable cmds : entry list;
  mutable clock : int;
  keymap : string Keymap.t option;
  symbols : (string -> limit:int -> string array) option;
  fz : Fuzzy.t;
}

let create ?keymap ?symbols () =
  { cmds = []; clock = 0; keymap; symbols; fz = Fuzzy.create () }

let entry r name = List.find_opt (fun e -> String.equal e.cmd.name name) r.cmds

let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r'

let unregister r name =
  match entry r name with
  | None -> ()
  | Some _ -> (
    r.cmds <- List.filter (fun e -> not (String.equal e.cmd.name name)) r.cmds;
    match r.keymap with Some km -> Keymap.unbind km name | None -> ())

let register r (c : t) =
  if String.equal c.name "" || String.exists is_space c.name then
    invalid_arg ("Command.register: bad name " ^ c.name);
  unregister r c.name;
  r.cmds <- { cmd = c; used = 0 } :: r.cmds;
  match r.keymap with
  | Some km -> List.iter (fun k -> Keymap.bind km ~scope:c.scope k c.name) c.chords
  | None -> ()

let find r name = match entry r name with Some e -> Some e.cmd | None -> None
let commands r = List.rev_map (fun e -> e.cmd) r.cmds

(* ---- Parsing ---- *)

type completing = Name of string option | Arg of int * arg | Extra | Unknown

type parsed = {
  command : t option;
  raw : string list;
  completing : completing;
  start : int;
  prefix : string;
}

let words s =
  let n = String.length s in
  let rec go i acc =
    if i >= n then List.rev acc
    else if is_space s.[i] then go (i + 1) acc
    else begin
      let j = ref i in
      while !j < n && not (is_space s.[!j]) do incr j done;
      go !j ((i, !j) :: acc)
    end
  in
  Array.of_list (go 0 [])

let first_is_symbol (c : t) = match c.args with { kind = Symbol; _ } :: _ -> true | _ -> false

let rtrim s =
  let n = ref (String.length s) in
  while !n > 0 && is_space s.[!n - 1] do decr n done;
  String.sub s 0 !n

let parse r s =
  let w = words s in
  let nw = Array.length w in
  let word k = let a, b = w.(k) in String.sub s a (b - a) in
  let trailing = nw = 0 || is_space s.[String.length s - 1] in
  let cur = if trailing then nw else nw - 1 in
  let start = if trailing then String.length s else fst w.(cur) in
  let prefix = if trailing then "" else word cur in
  let found =
    if nw = 0 then None
    else
      match find r (word 0) with
      | Some c -> Some (c, 0)
      | None -> (
          if nw < 2 then None
          else match find r (word 1) with Some c when first_is_symbol c -> Some (c, 1) | _ -> None)
  in
  match found with
  | None ->
      let completing = if cur = 0 then Name None else if cur = 1 then Name (Some (word 0)) else Unknown in
      { command = None; raw = []; completing; start; prefix }
  | Some (c, ni) ->
      let subject = if ni = 1 then Some (word 0) else None in
      (* Word k's argument position. *)
      let apos k = if k < ni then k else k - 1 in
      let nargs = List.length c.args in
      let last_text = match List.rev c.args with { kind = Text; _ } :: _ -> true | _ -> false in
      let text_at = nargs - 1 in
      let raw = ref [] in
      (try
         for k = 0 to nw - 1 do
           if k <> ni then begin
             let p = apos k in
             if last_text && p = text_at then begin
               raw := rtrim (String.sub s (fst w.(k)) (String.length s - fst w.(k))) :: !raw;
               raise Exit
             end
             else raw := word k :: !raw
           end
         done
       with Exit -> ());
      let completing =
        if cur = ni then Name subject
        else begin
          let p = apos cur in
          let p = if last_text && p > text_at then text_at else p in
          if p < nargs then Arg (p, List.nth c.args p) else Extra
        end
      in
      let start, prefix =
        match completing with
        | Arg (p, _) when last_text && p = text_at && cur >= 0 ->
            (* The text argument starts at its first word. *)
            let k = if p < ni then p else p + 1 in
            if k < nw then (fst w.(k), String.sub s (fst w.(k)) (String.length s - fst w.(k))) else (start, prefix)
        | _ -> (start, prefix)
      in
      { command = Some c; raw = List.rev !raw; completing; start; prefix }

(* ---- Completion ---- *)

type candidate = { text : string; label : string; hits : int array; keys : Keymap.seq list; command : t option }

let keys r scope name = match r.keymap with Some km -> Keymap.keys_for km ~scope name | None -> []

let command_candidates r ~scope ~only_symbol_first prefix =
  let fz = r.fz in
  Fuzzy.set_query fz prefix;
  let scored =
    List.filter_map
      (fun e ->
        let c = e.cmd in
        if only_symbol_first && not (first_is_symbol c) then None
        else begin
          let sn = Fuzzy.score fz c.name in
          let hn = if sn > 0 then Fuzzy.positions fz else [||] in
          let st = Fuzzy.score fz c.title in
          let ht = if st > 0 then Fuzzy.positions fz else [||] in
          if sn = 0 && st = 0 then None
          else begin
            let score, label, hits = if st >= sn then (st, c.title, ht) else (sn, c.name, hn) in
            Some (score, e.used, { text = c.name; label; hits; keys = keys r scope c.name; command = Some c })
          end
        end)
      (List.rev r.cmds)
  in
  let cmp (s1, u1, c1) (s2, u2, c2) =
    if s1 <> s2 then Int.compare s2 s1
    else if u1 <> u2 then Int.compare u2 u1
    else String.compare c1.label c2.label
  in
  List.map (fun (_, _, c) -> c) (List.stable_sort cmp scored)

let value_candidates fz prefix (values : string array) =
  Fuzzy.set_query fz prefix;
  let l =
    List.filter_map
      (fun v ->
        let s = Fuzzy.score fz v in
        if s > 0 then Some (s, { text = v; label = v; hits = Fuzzy.positions fz; keys = []; command = None })
        else None)
      (Array.to_list values)
  in
  List.map snd (List.stable_sort (fun (a, _) (b, _) -> Int.compare b a) l)

let symbol_candidates r prefix limit =
  match r.symbols with
  | None -> []
  | Some f ->
      let fz = r.fz in
      Fuzzy.set_query fz prefix;
      Array.to_list
        (Array.map
           (fun sym ->
             let hits = if Fuzzy.score fz sym > 0 then Fuzzy.positions fz else [||] in
             { text = sym; label = sym; hits; keys = []; command = None })
           (f prefix ~limit))

let rec take n = function x :: l when n > 0 -> x :: take (n - 1) l | _ -> []

let complete ?(limit = 20) ?(scope = []) r s =
  let p = parse r s in
  let l =
    match p.completing with
    | Name None ->
        let cs = command_candidates r ~scope ~only_symbol_first:false p.prefix in
        if String.equal p.prefix "" then cs else cs @ symbol_candidates r p.prefix limit
    | Name (Some _) -> command_candidates r ~scope ~only_symbol_first:true p.prefix
    | Arg (_, { kind = Symbol; _ }) -> symbol_candidates r p.prefix limit
    | Arg (_, { kind = Interval; _ }) -> value_candidates r.fz p.prefix common_intervals
    | Arg (_, { kind = Choice cs; _ }) -> value_candidates r.fz p.prefix cs
    | Arg (_, { kind = Int | Float | Text; _ }) | Extra | Unknown -> []
  in
  (p, Array.of_list (take limit l))

(* ---- Running ---- *)

let choice cs w =
  let lw = String.lowercase_ascii w in
  match Array.find_opt (fun c -> String.equal (String.lowercase_ascii c) lw) cs with
  | Some c -> Some c
  | None -> (
      let n = String.length lw in
      let pre c = String.length c >= n && String.equal (String.lowercase_ascii (String.sub c 0 n)) lw in
      match List.filter pre (Array.to_list cs) with [ c ] when n > 0 -> Some c | _ -> None)

let value (a : arg) w : (Value.t, string) result =
  let bad what = Error (a.name ^ ": " ^ w ^ " is not " ^ what) in
  match a.kind with
  | Symbol -> Ok (Value.Symbol w)
  | Text -> Ok (Value.Text w)
  | Interval -> ( match interval_of_string w with Some i -> Ok (Value.Interval i) | None -> bad "an interval")
  | Int -> ( match int_of_string_opt w with Some i -> Ok (Value.Int i) | None -> bad "an integer")
  | Float -> ( match float_of_string_opt w with Some f -> Ok (Value.Float f) | None -> bad "a number")
  | Choice cs -> (
      match choice cs w with
      | Some c -> Ok (Value.Choice c)
      | None -> bad ("one of " ^ String.concat ", " (Array.to_list cs)))

let run r (c : t) raw =
  let rec go args raw acc =
    match (args, raw) with
    | [], [] -> Ok (List.rev acc)
    | [], w :: _ -> Error (c.name ^ ": unexpected " ^ w)
    | a :: args, w :: raw -> ( match value a w with Ok v -> go args raw (v :: acc) | Error e -> Error e)
    | a :: args, [] -> (
        match a.default with Some v -> go args [] (v :: acc) | None -> Error (c.name ^ ": missing " ^ a.name))
  in
  match go c.args raw [] with
  | Error e -> Error e
  | Ok vs ->
      r.clock <- r.clock + 1;
      (match entry r c.name with Some e -> e.used <- r.clock | None -> ());
      c.run vs;
      Ok ()

let exec r s =
  let p = parse r s in
  match p.command with
  | Some c -> run r c p.raw
  | None -> (
      match words s with
      | [||] -> Error "empty command"
      | _ -> Error ("unknown command: " ^ String.trim s))

let invoke r name = match find r name with Some c -> run r c [] | None -> Error ("unknown command: " ^ name)
