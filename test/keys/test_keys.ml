(* Keymap, Fuzzy and Command: unit checks plus qcheck properties. *)
open Keys

let fails = ref 0

let check name ok =
  if not ok then begin
    incr fails;
    print_endline ("FAIL " ^ name)
  end

let k = Keymap.parse_exn
let key ?ctrl ?alt ?shift ?meta ?code s = Option.get (Keymap.key ?ctrl ?alt ?shift ?meta ?code s)

(* ---- Chords ---- *)

let () =
  List.iter
    (fun (s, canon) ->
      match Keymap.parse s with
      | None -> check ("parse " ^ s) false
      | Some q -> check ("print " ^ s ^ " -> " ^ Keymap.to_string q) (String.equal (Keymap.to_string q) canon))
    [ ("Mod-k", "Mod-k"); ("g c", "g c"); ("F8", "F8"); ("Shift-ArrowUp", "Shift-ArrowUp");
      ("shift-up", "Shift-ArrowUp"); ("G", "G"); ("Shift-g", "G"); ("Ctrl-K", "Ctrl-k");
      ("Ctrl-Shift-k", "Ctrl-Shift-k"); ("cmd-alt-ctrl-x", "Ctrl-Alt-Meta-x"); ("Ctrl--", "Ctrl--");
      ("-", "-"); ("esc", "Escape"); ("  g   g  ", "g g"); ("Mod-Shift-Enter", "Mod-Shift-Enter");
      ("f12", "F12"); ("Alt-é", "Alt-é") ];
  List.iter (fun s -> check ("reject " ^ s) (Option.is_none (Keymap.parse s)))
    [ ""; "Hyper-k"; "Ctrl-"; "F0"; "F36"; "Ctrl-Nope"; "ab"; "Shift-1"; "Shift-?"; "Ctrl-Shift-/" ];
  check "parse_exn raises" (try ignore (k "Hyper-k"); false with Invalid_argument _ -> true);
  check "display mac" (String.equal (Keymap.to_string ~platform:Mac (k "Mod-k")) "Cmd-k");
  check "display other" (String.equal (Keymap.to_string ~platform:Other (k "Mod-k")) "Ctrl-k");
  check "event caps lock" (Keymap.equal [ key "K" ] (k "k"));
  check "event shift letter" (Keymap.equal [ key ~shift:true "K" ] (k "Shift-k"));
  check "event shift symbol" (Keymap.equal [ key ~shift:true "?" ] (k "?"));
  check "event space" (Keymap.equal [ key " " ] (k "Space"));
  check "event modifier alone" (Option.is_none (Keymap.key "Shift"));
  (* Layouts: the physical key stands in for what the layout typed, with a modifier held. *)
  check "mac option-k" (Keymap.equal [ key ~alt:true ~code:"KeyK" "\xcb\x9a" ] (k "Alt-k"));
  check "russian ctrl-c" (Keymap.equal [ key ~ctrl:true ~code:"KeyC" "\xd1\x81" ] (k "Ctrl-c"));
  check "dead key" (Keymap.equal [ key ~alt:true ~code:"KeyE" "Dead" ] (k "Alt-e"));
  check "dvorak keeps its letter" (Keymap.equal [ key ~ctrl:true ~code:"KeyV" "k" ] (k "Ctrl-k"));
  check "no modifier: as typed" (Keymap.equal [ key ~code:"KeyC" "\xd1\x81" ] [ key "\xd1\x81" ]);
  check "ascii symbol as typed" (Keymap.equal [ key ~ctrl:true ~code:"BracketLeft" "[" ] (k "Ctrl-["));
  (* Keycaps and text fields. *)
  let c = List.hd (k "Mod-Shift-k") in
  check "modifiers" (Keymap.modifiers c = [ Mod; Shift ] && String.equal (Keymap.key_name c) "k");
  check "printable" (List.for_all (fun s -> Keymap.printable (List.hd (k s))) [ "a"; "G"; "?"; "Space"; "\xc3\xa9" ]);
  check "not printable" (not (List.exists (fun s -> Keymap.printable (List.hd (k s))) [ "Ctrl-a"; "Mod-k"; "Alt-x"; "Enter"; "F8"; "ArrowUp" ]))

(* Round trip over random chords. *)
let gen_chord =
  let open QCheck.Gen in
  let keys =
    [| "a"; "k"; "z"; "1"; "?"; "["; "-"; "="; "Enter"; "Escape"; "Tab"; "Space"; "ArrowUp"; "Home"; "PageDown";
       "F1"; "F12"; "F24" |]
  in
  map2
    (fun m i ->
      let s = String.concat "" (List.filteri (fun b _ -> m land (1 lsl b) <> 0) [ "Mod-"; "Ctrl-"; "Alt-"; "Shift-"; "Meta-" ]) in
      s ^ keys.(i))
    (int_bound 31) (int_bound (Array.length keys - 1))

let round_trip =
  QCheck.Test.make ~count:2000 ~name:"keymap: parse (to_string s) = s"
    QCheck.(make ~print:(String.concat " ") Gen.(list_size (int_range 1 3) gen_chord))
    (fun parts ->
      match Keymap.parse (String.concat " " parts) with
      | None -> QCheck.assume_fail ()  (* Shift with a character *)
      | Some s -> ( match Keymap.parse (Keymap.to_string s) with Some s' -> Keymap.equal s s' | None -> false))

(* ---- Feeding ---- *)

let () =
  let km = Keymap.create ~platform:Mac ~timeout:1.0 () in
  Keymap.bind km (k "Mod-k") "palette";
  Keymap.bind km (k "g c") "goto.chart";
  Keymap.bind km (k "g l") "goto.ladder";
  Keymap.bind km (k "b") "global.b";
  Keymap.bind km ~scope:"ladder" (k "b") "ladder.buy";
  Keymap.bind km ~scope:"ladder" (k "g g") "ladder.top";
  let feed ?(scope = []) now c = Keymap.feed km ~scope ~now c in
  let fired name = function Keymap.Fired a -> String.equal a name | _ -> false in
  let pending = function Keymap.Pending -> true | _ -> false in
  let unbound = function Keymap.Unbound -> true | _ -> false in
  check "mod is cmd on mac" (fired "palette" (feed 0. (key ~meta:true "k")));
  check "ctrl-k unbound on mac" (unbound (feed 0. (key ~ctrl:true "k")));
  check "seq: g pending" (pending (feed 1. (key "g")));
  check "seq: pending keys" (Keymap.equal (Keymap.pending km ~now:1.2) (k "g"));
  check "seq: pending expires" (Keymap.pending km ~now:2.5 = []);
  check "seq: g c fires" (fired "goto.chart" (feed 1.5 (key "c")));
  check "seq: reset after fire" (match Keymap.pending km ~now:1.6 with [] -> true | _ -> false);
  ignore (feed 10. (key "g"));
  check "timeout: c alone after 1.5s" (unbound (feed 11.5 (key "c")));
  ignore (feed 20. (key "g"));
  check "within timeout" (fired "goto.ladder" (feed 20.9 (key "l")));
  ignore (feed 30. (key "g"));
  check "broken seq is unbound" (unbound (feed 30.1 (key "x")));
  check "after broken seq, fresh" (fired "global.b" (feed 30.2 (key "b")));
  check "scope: inner wins" (fired "ladder.buy" (feed ~scope:[ "ladder" ] 40. (key "b")));
  check "scope: outer when not focused" (fired "global.b" (feed ~scope:[ "chart" ] 41. (key "b")));
  check "scope: inner prefix wins" (pending (feed ~scope:[ "ladder" ] 42. (key "g")));
  check "scope: inner seq" (fired "ladder.top" (feed ~scope:[ "ladder" ] 42.1 (key "g")));
  check "scope: global through inner" (fired "palette" (feed ~scope:[ "ladder" ] 43. (key ~meta:true "k")));
  ignore (feed 50. (key "g"));
  Keymap.cancel km;
  check "cancel" (unbound (feed 50.1 (key "c")));
  (* Cheat sheet: the ladder's b hides the global b; g c still reaches the global binding through the ladder's g g. *)
  let names = List.map (fun (b : Keymap.binding) -> b.action) (Keymap.bindings km ~scope:[ "ladder" ]) in
  check "bindings in ladder" (names = [ "ladder.buy"; "ladder.top"; "palette"; "goto.chart"; "goto.ladder" ]);
  let names = List.map (fun (b : Keymap.binding) -> b.action) (Keymap.bindings km ~scope:[]) in
  check "bindings global" (names = [ "palette"; "goto.chart"; "goto.ladder"; "global.b" ]);
  check "bindings resolve Mod" (match Keymap.bindings km ~scope:[] with b :: _ -> Keymap.equal b.keys [ key ~meta:true "k" ] | [] -> false);
  (* Conflicts. *)
  Keymap.bind km (k "g") "goto";
  Keymap.bind km (k "Mod-k") "other";
  Keymap.bind km (k "Mod-k") "palette";
  let cs = Keymap.conflicts km in
  let has_prefix = List.exists (function Keymap.Prefix { short = _, "goto"; long = _, "goto.chart"; _ } -> true | _ -> false) cs in
  let has_same = List.exists (function Keymap.Same { actions = "palette", "other"; _ } -> true | _ -> false) cs in
  check "conflict prefix" has_prefix;
  check "conflict same" has_same;
  check "no self conflict" (not (List.exists (function Keymap.Same { actions = a, b; _ } -> String.equal a b | _ -> false) cs));
  check "no cross-scope conflict" (not (List.exists (function Keymap.Same { keys; _ } -> Keymap.equal keys (k "b") | _ -> false) cs));
  check "g fires before g c" (fired "goto" (feed 60. (key "g")));
  Keymap.unbind km "goto";
  Keymap.unbind km "other";
  check "unbind" (pending (feed 70. (key "g")));
  Keymap.cancel km

(* ---- Overrides ---- *)

let () =
  let km = Keymap.create ~timeout:1.0 () in
  Keymap.bind km (k "Mod-k") "palette";
  Keymap.bind km (k "Mod-w") "close";
  Keymap.bind km ~scope:"ladder" (k "c") "center";
  Keymap.override km "palette" [ k "Mod-p"; k "F1" ];
  Keymap.override km "close" [];
  Keymap.override km ~scope:"ladder" "center" [ k "c c" ];
  let saved = Keymap.save km in
  let km2 = Keymap.create ~timeout:1.0 () in
  Keymap.bind km2 (k "Mod-k") "palette";
  Keymap.bind km2 (k "Mod-w") "close";
  Keymap.bind km2 ~scope:"ladder" (k "c") "center";
  let errs = Keymap.load km2 (saved ^ "\nbogus line\n* palette = Hyper-q\n") in
  check "load errors" (List.length errs = 2);
  check "save/load stable" (String.equal (Keymap.save km2) saved);
  let fired km now c = match Keymap.feed km ~scope:[ "ladder" ] ~now c with Keymap.Fired a -> a | _ -> "" in
  check "override replaces" (String.equal (fired km2 0. (key ~ctrl:true "p")) "palette");
  check "override second" (String.equal (fired km2 0. (key "F1")) "palette");
  check "old default gone" (String.equal (fired km2 0. (key ~ctrl:true "k")) "");
  check "unbound by override" (String.equal (fired km2 0. (key ~ctrl:true "w")) "");
  ignore (fired km2 1. (key "c"));
  check "scoped override" (String.equal (fired km2 1.1 (key "c")) "center");
  ignore (Keymap.load km2 "");
  check "load nothing resets" (String.equal (fired km2 2. (key ~ctrl:true "k")) "palette");
  (* An override works before, and without, a default binding. *)
  let km3 = Keymap.create ~timeout:1.0 () in
  ignore (Keymap.load km3 "* later = x\n");
  check "override with no default" (String.equal (fired km3 0. (key "x")) "later");
  Keymap.bind km3 (k "y") "later";
  check "override then bind" (String.equal (fired km3 0. (key "x")) "later" && String.equal (fired km3 0. (key "y")) "");
  let origins = List.map (fun (b : Keymap.binding) -> (b.action, b.origin)) (Keymap.all km3) in
  check "all with origins" (origins = [ ("later", Replaced); ("later", Override) ])

(* ---- TTY ---- *)

let vt100 = { Keymap.xterm with modified_special = false; fkeys = 4 }

let () =
  let r tty p s = Option.is_some (Keymap.unreachable tty p (k s)) in
  check "cmd on mac in tty" (r Keymap.xterm Mac "Mod-k");
  check "ctrl on linux in tty" (not (r Keymap.xterm Other "Mod-k"));
  check "ctrl-i is tab" (r Keymap.xterm Other "Ctrl-i");
  check "ctrl-shift-k" (r Keymap.xterm Other "Ctrl-Shift-k");
  check "ctrl-1" (r Keymap.xterm Other "Ctrl-1");
  check "shift-enter" (r Keymap.xterm Other "Shift-Enter");
  check "shift-tab ok" (not (r Keymap.xterm Other "Shift-Tab"));
  check "shift-up xterm ok" (not (r Keymap.xterm Other "Shift-ArrowUp"));
  check "shift-up vt100" (r vt100 Other "Shift-ArrowUp");
  check "F13 xterm" (r Keymap.xterm Other "F13");
  check "kitty ctrl-i" (not (r Keymap.kitty Other "Ctrl-i"));
  check "kitty cmd" (not (r Keymap.kitty Mac "Mod-k"));
  check "plain keys" (not (r vt100 Other "g c"));
  check "alt-x ok" (not (r Keymap.xterm Other "Alt-x"));
  let km = Keymap.create ~platform:Mac ~timeout:1.0 () in
  Keymap.bind km (k "Mod-k") "palette";
  Keymap.bind km (k "g c") "chart";
  let blocked = List.filter (fun (b : Keymap.binding) -> Option.is_some (Keymap.unreachable Keymap.xterm Other b.keys)) (Keymap.bindings km ~scope:[]) in
  check "unreachable over bindings" (match blocked with [ b ] -> String.equal b.action "palette" | _ -> false)

(* ---- Fuzzy ---- *)

let is_subseq q c =
  let q = String.lowercase_ascii q and c = String.lowercase_ascii c in
  let i = ref 0 in
  String.iter (fun ch -> if !i < String.length q && ch = q.[!i] then incr i) c;
  !i = String.length q

let alpha = QCheck.Gen.(oneof [ char_range 'a' 'e'; char_range 'A' 'E'; oneof_list [ '_'; ' '; '1'; '-' ] ])
let gen_str n = QCheck.Gen.(string_size ~gen:alpha (int_range 0 n))

let fz_subseq =
  QCheck.Test.make ~count:5000 ~name:"fuzzy: match iff subsequence; positions increasing and right"
    QCheck.(make ~print:(fun (a, b) -> a ^ " / " ^ b) Gen.(pair (gen_str 5) (gen_str 24)))
    (fun (q, c) ->
      let f = Fuzzy.create () in
      Fuzzy.set_query f q;
      let s = Fuzzy.score f c in
      if not (is_subseq q c) then s = 0
      else
        s > 0
        &&
        let p = Fuzzy.positions f in
        let ok = ref true in
        Array.iteri
          (fun i j ->
            if j < 0 || j >= String.length c || (i > 0 && j <= p.(i - 1)) then ok := false
            else if Char.lowercase_ascii c.[j] <> Char.lowercase_ascii q.[i] then ok := false)
          p;
        !ok)

let fz_prefix =
  QCheck.Test.make ~count:5000 ~name:"fuzzy: an exact prefix outranks a scattered match"
    QCheck.(make ~print:(fun (a, b, c) -> a ^ " / " ^ b ^ " / " ^ c) Gen.(triple (gen_str 6) (gen_str 10) (gen_str 30)))
    (fun (q, rest, other) ->
      QCheck.assume (String.length q > 0);
      let pre = q ^ rest in
      let starts =
        String.length other >= String.length q
        && String.equal (String.lowercase_ascii (String.sub other 0 (String.length q))) (String.lowercase_ascii q)
      in
      QCheck.assume (is_subseq q other && not starts);
      let f = Fuzzy.create () in
      Fuzzy.set_query f q;
      Fuzzy.score f pre > Fuzzy.score f other)

let fz_top =
  QCheck.Test.make ~count:300 ~name:"fuzzy: top k equals sorting every score"
    QCheck.(make Gen.(pair (gen_str 3) (list_size (int_range 0 60) (gen_str 12))))
    (fun (q, l) ->
      let table = Array.of_list l in
      let f = Fuzzy.create () in
      Fuzzy.set_query f q;
      let all = List.filter (fun (s, _, _) -> s > 0) (List.mapi (fun i c -> (Fuzzy.score f c, String.length c, i)) l) in
      let sorted = List.sort (fun (s1, l1, i1) (s2, l2, i2) -> compare (-s1, l1, i1) (-s2, l2, i2)) all in
      let want = List.filteri (fun r _ -> r < 7) sorted |> List.map (fun (_, _, i) -> i) in
      Array.to_list (Fuzzy.top f ~k:7 table) = want)

let () =
  let f = Fuzzy.create () in
  let sc q c = Fuzzy.set_query f q; Fuzzy.score f c in
  check "fuzzy btc" (sc "btc" "BTCUSDT" > sc "btc" "BATCH");
  check "fuzzy word starts" (sc "oc" "open chart" > sc "oc" "focus");
  check "fuzzy consecutive" (sc "chart" "chart.open" > sc "chart" "c-h-a-r-t");
  check "fuzzy camel" (sc "sr" "splitRight" > sc "sr" "sorter");
  check "fuzzy case" (sc "BtC" "btcusdt" = sc "btc" "BTCUSDT");
  check "fuzzy empty" (sc "" "anything" = 1);
  check "fuzzy too long" (sc "abcdef" "abc" = 0);
  (* Growing past the initial scratch. *)
  let long = String.make 3000 'x' ^ "abc" in
  check "fuzzy long" (sc "xabc" long > 0 && (Fuzzy.positions f).(3) = 3002);
  Fuzzy.set_query f "eth";
  let t = [| "SETH"; "ETHUSDT"; "ETH"; "ETHBTC"; "BTC" |] in
  check "top order" (Fuzzy.top f ~k:3 t = [| 2; 3; 1 |]);
  check "top k = 0" (Fuzzy.top f ~k:0 t = [||])

(* The rule in fuzzy.mli: a placement's score, and the best by brute force. *)
let cls ch = if ch >= 'a' && ch <= 'z' then 1 else if ch >= 'A' && ch <= 'Z' then 2 else if ch >= '0' && ch <= '9' then 3 else 0
let word_start c j = j = 0 || (cls c.[j] <> 0 && cls c.[j - 1] = 0) || (cls c.[j] = 2 && cls c.[j - 1] = 1)

let placement c ps =
  let score i j =
    let gap = if i = 0 then 0 else j - ps.(i - 1) - 1 in
    let bonus = if (i > 0 && gap = 0) || word_start c j then 8 else 0 in
    16 + bonus - if gap = 0 then 0 else Int.min (gap + 2) 6
  in
  Array.fold_left ( + ) 0 (Array.mapi score ps)

let rec placements q c i from =
  if i = String.length q then [ [] ]
  else
    List.concat_map
      (fun j -> if Char.lowercase_ascii c.[j] = Char.lowercase_ascii q.[i] then List.map (List.cons j) (placements q c (i + 1) (j + 1)) else [])
      (List.init (Int.max 0 (String.length c - from)) (fun d -> from + d))

let prefix q c = String.length c >= String.length q && String.equal (String.lowercase_ascii (String.sub c 0 (String.length q))) (String.lowercase_ascii q)

let reference q c =
  if String.equal q "" then 1
  else
    match List.map (fun p -> placement c (Array.of_list p)) (placements q c 0 0) with
    | [] -> 0
    | l -> Int.max 1 (List.fold_left Int.max min_int l + if prefix q c then 32 else 0)

let fz_reference =
  QCheck.Test.make ~count:5000 ~name:"fuzzy: score and positions follow the rule (brute force)"
    QCheck.(make ~print:(fun (a, b) -> a ^ " / " ^ b) Gen.(pair (gen_str 4) (gen_str 16)))
    (fun (q, c) ->
      let f = Fuzzy.create () in
      Fuzzy.set_query f q;
      let s = Fuzzy.score f c in
      s = reference q c && (s <= 1 || placement c (Fuzzy.positions f) + (if prefix q c then 32 else 0) = s))

let () =
  let f = Fuzzy.create () in
  let sc q c = Fuzzy.set_query f q; Fuzzy.score f c in
  (* The ranking the rule is for. *)
  check "rank oc" (sc "oc" "overview chart" > sc "oc" "focus" && sc "oc" "open chart" > sc "oc" "focus");
  check "rank far initials" (sc "oc" "open the very long chart" = sc "oc" "overview chart");
  check "rank prefix" (sc "ord" "orders" > sc "ord" "show orders" && sc "ord" "show orders" > sc "ord" "board");
  check "rank close gap" (sc "ab" "axb" > sc "ab" "axxxxb")

(* Feeding, against a model written from the .mli's words: keys typed
   within the timeout pile up, the innermost scope with a binding that
   equals or extends them decides, an exact match fires. *)
let feed_model =
  let open QCheck in
  let seq = Gen.(map (String.concat " ") (list_size (int_range 1 2) (oneof_list [ "a"; "b"; "c" ]))) in
  let binding = Gen.(pair (oneof_list [ ""; "x" ]) seq) in
  let event = Gen.(triple (oneof_list [ [], []; [ "x" ], [ "x" ] ] |> map fst) (oneof_list [ 0.3; 0.6; 2.0 ]) (oneof_list [ "a"; "b"; "c"; "d" ])) in
  Test.make ~count:1000 ~name:"keymap: feed agrees with a model"
    (make Gen.(pair (list_size (int_range 0 8) binding) (list_size (int_range 1 20) event)))
    (fun (binds, events) ->
      let km = Keymap.create ~timeout:1.0 () in
      List.iteri (fun i (scope, ks) -> Keymap.bind km ~scope (k ks) (string_of_int i)) binds;
      let typed = ref [] and last = ref 0. and now = ref 0. in
      List.for_all
        (fun (scope, dt, c) ->
          now := !now +. dt;
          if !now -. !last > 1.0 then typed := [];
          last := !now;
          let t = !typed @ [ c ] in
          let tk = String.concat " " t in
          let starts ks = String.equal ks tk || String.starts_with ~prefix:(tk ^ " ") ks in
          let here s = List.filteri (fun _ (sc, ks) -> String.equal sc s && starts ks) binds in
          let want =
            match List.find_opt (fun s -> here s <> []) (scope @ [ "" ]) with
            | None -> typed := []; Keymap.Unbound
            | Some s -> (
                let rec first i = function [] -> None | (sc, ks) :: r -> if String.equal sc s && String.equal ks tk then Some i else first (i + 1) r in
                match first 0 binds with Some i -> typed := []; Keymap.Fired (string_of_int i) | None -> typed := t; Keymap.Pending)
          in
          Keymap.feed km ~scope ~now:!now (key c) = want)
        events)

(* ---- Commands ---- *)

let intervals = [ "1s"; "5s"; "1m"; "5m"; "15m"; "1h"; "4h"; "1d"; "1M" ]
let interval = Command.Word { what = "an interval"; values = intervals; valid = (fun s -> List.mem s intervals) }
let arg ?default name kind = { Command.name; kind; default }

let () =
  let km = Keymap.create ~timeout:1.0 () in
  let symbols = [| "BTCUSDT"; "ETHUSDT"; "BTCEUR"; "SOLUSDT" |] in
  let sf = Fuzzy.create () in
  let symbol_fn prefix ~limit =
    Fuzzy.set_query sf prefix;
    Array.map (fun i -> symbols.(i)) (Fuzzy.top sf ~k:limit symbols)
  in
  let r = Command.create ~keymap:km ~symbols:symbol_fn () in
  let last = ref [] in
  let record name vs = last := name :: List.map (function
    | Command.Value.Symbol s -> "sym:" ^ s
    | Word w -> "ivl:" ^ w
    | Int i -> "int:" ^ string_of_int i
    | Float f -> "float:" ^ string_of_float f
    | Choice c -> "choice:" ^ c
    | Text t -> "text:" ^ t) vs in
  Command.register r
    (Command.make "chart" ~title:"Open chart" ~args:[ arg "symbol" Symbol; arg "interval" interval ~default:(Word "1m") ]
       ~chords:[ k "Mod-Shift-c" ] (record "chart"));
  Command.register r (Command.make "split" ~title:"Split pane" ~args:[ arg "dir" (Choice [| "left"; "right"; "up"; "down" |]) ] (record "split"));
  Command.register r (Command.make "ladder" ~title:"Open ladder" ~args:[ arg "symbol" Symbol ] (record "ladder"));
  Command.register r (Command.make "note" ~args:[ arg "size" Int; arg "text" Text ] (record "note"));
  Command.register r (Command.make "price" ~args:[ arg "p" Float ] (record "price"));
  Command.register r (Command.make "layout.save" ~title:"Save layout" ~chords:[ k "Mod-s" ] (record "save"));
  Command.register r (Command.make "zoom" (record "zoom"));
  let ok s = match Command.exec r s with Ok () -> true | Error e -> print_endline ("  " ^ s ^ ": " ^ e); false in
  let err s = match Command.exec r s with Ok () -> false | Error _ -> true in
  check "exec subject first" (ok "BTCUSDT chart 5m" && !last = [ "chart"; "sym:BTCUSDT"; "ivl:5m" ]);
  check "R1 exec subject, then name last" (ok "BTCUSDT chart" && !last = [ "chart"; "sym:BTCUSDT"; "ivl:1m" ]);
  check "exec name first" (ok "chart ETHUSDT 1h" && !last = [ "chart"; "sym:ETHUSDT"; "ivl:1h" ]);
  check "exec default" (ok "chart SOLUSDT" && !last = [ "chart"; "sym:SOLUSDT"; "ivl:1m" ]);
  check "exec choice" (ok "split right" && !last = [ "split"; "choice:right" ]);
  check "exec choice case" (ok "split LEFT" && !last = [ "split"; "choice:left" ]);
  check "exec text" (ok "note 3 buy the  dip  " && !last = [ "note"; "int:3"; "text:buy the  dip" ]);
  check "exec numbers" (ok "price -1.5e3" && ok "price +2" && ok "note -7 x");
  check "R11 exec rejects nan, inf, hex, underscores" (List.for_all err [ "price nan"; "price inf"; "price 1e999"; "price 0x1p3"; "note 0x10 x"; "note 1_000 x"; "note - x" ]);
  check "exec bad word" (err "chart BTCUSDT 5x");
  check "exec missing" (err "split");
  check "exec bad choice" (err "split r");
  check "exec extra" (err "split left now");
  check "exec unknown" (err "frobnicate");
  check "exec subject needs symbol-first" (err "BTCUSDT split left");
  (* Parsing. *)
  let p = Command.parse r "BTCUSDT chart 5" in
  check "parse completing interval"
    (match p.completing with Arg (1, { kind = Word _; _ }) -> p.start = 14 && String.equal p.prefix "5" | _ -> false);
  let p = Command.parse r "split " in
  check "parse after space" (match p.completing with Arg (0, { kind = Choice _; _ }) -> p.start = 6 && String.equal p.prefix "" | _ -> false);
  let p = Command.parse r "BTCUSDT ch" in
  check "parse name after subject" (match p.completing with Name (Some "BTCUSDT") -> p.start = 8 | _ -> false);
  let p = Command.parse r "spl" in
  check "parse name" (match p.completing with Name None -> Option.is_none p.command | _ -> false);
  let p = Command.parse r "split left " in
  check "parse past the last" (match p.completing with Nothing -> true | _ -> false);
  let p = Command.parse r "note 3 some te" in
  check "parse text" (match p.completing with Arg (1, { kind = Text; _ }) -> String.equal p.prefix "some te" && p.start = 7 | _ -> false);
  let p = Command.parse r "" in
  check "parse empty" (match p.completing with Name None -> p.start = 0 | _ -> false);
  (* Completion. *)
  let complete ?limit s = Command.complete ?limit r s in
  let names (c : Command.completion) = Array.to_list (Array.map (fun (h : Command.command_hit) -> h.command.name) c.commands) in
  let values (c : Command.completion) = Array.to_list (Array.map (fun (h : Command.value_hit) -> h.text) c.values) in
  check "complete words" (match values (complete "chart BTCUSDT 1") with "1s" :: _ -> true | _ -> false);
  check "R10 complete prefers the case typed" (match values (complete "chart BTCUSDT 1M") with "1M" :: "1m" :: _ -> true | _ -> false);
  check "complete choices" (values (complete "split ") = [ "left"; "right"; "up"; "down" ]);
  check "complete choice fuzzy" (values (complete "split ri") = [ "right" ]);
  check "complete symbol arg" (match values (complete "ladder btc") with "BTCEUR" :: "BTCUSDT" :: _ -> true | _ -> false);
  check "complete after subject: symbol-first only" (names (complete "BTCUSDT ") = [ "chart"; "ladder" ]);
  check "complete name + symbols" (List.mem "BTCUSDT" (values (complete "btc")));
  check "complete int: none" (let c = complete "note " in c.commands = [||] && c.values = [||]);
  let c = complete ~limit:3 "t" in
  check "R12 complete: commands and symbols apart" (Array.length c.commands = 3 && Array.length c.values = 3);
  (* Recency: "note" ran last, then "price", so they rank first with nothing typed. *)
  check "recency" (match names (complete "") with "note" :: "price" :: "split" :: "chart" :: _ -> true | _ -> false);
  ignore (Command.invoke r "layout.save");
  check "invoke + recency" (match names (complete "") with "layout.save" :: _ -> true | _ -> false);
  Command.register r (Command.make "layout.save" ~title:"Save layout" ~chords:[ k "Mod-s" ] (record "save"));
  check "R15 recency kept on re-register" (match names (complete "") with "layout.save" :: _ -> true | _ -> false);
  check "invoke missing arg" (Result.is_error (Command.invoke r "split"));
  (* The palette. *)
  let search s = Array.to_list (Array.map (fun (h : Command.command_hit) -> h.command.name) (Command.search r s)) in
  check "R2 search multi-word titles" (match search "save layout" with "layout.save" :: _ -> true | _ -> false);
  check "search three words" (match search "open chart  " with "chart" :: _ -> true | _ -> false);
  let h = (Command.search r "save").(0) in
  check "search hits both" (String.equal h.command.name "layout.save" && h.title_hits = [| 0; 1; 2; 3 |] && h.name_hits = [| 7; 8; 9; 10 |]);
  check "search keys" (List.length h.keys = 1);
  (* Keymap integration. *)
  check "chords bound" (match Keymap.feed km ~scope:[] ~now:0. (key ~ctrl:true "s") with Fired "layout.save" -> true | _ -> false);
  Keymap.override km "zoom" [ k "z" ];
  check "R3 override a command with no chord" (match Keymap.feed km ~scope:[] ~now:0. (key "z") with Fired "zoom" -> true | _ -> false);
  check "R3 its keys shown" (match Command.search r "zoom" with [| { keys = [ _ ]; _ } |] -> true | _ -> false);
  Command.unregister r "layout.save";
  check "unregister unbinds" (match Keymap.feed km ~scope:[] ~now:0. (key ~ctrl:true "s") with Unbound -> true | _ -> false);
  check "unregister" (Result.is_error (Command.invoke r "layout.save") && List.length (names (complete "")) = 6)

(* ---- Review regressions without a home above ---- *)

let () =
  check "R5 top k=0 on a fresh query" (Fuzzy.top (Fuzzy.create ()) ~k:0 [| "a" |] = [||]);
  check "R6 Shift-1 rejected" (Option.is_none (Keymap.parse "Shift-1"));
  check "R7 Mac Option-k is Alt-k" (Keymap.equal [ key ~alt:true ~code:"KeyK" "\xcb\x9a" ] (k "Alt-k"));
  let f = Fuzzy.create () in
  Fuzzy.set_query f "oc";
  let a = Fuzzy.score f "overview chart" in
  check "R13 oc: overview chart over focus" (a > Fuzzy.score f "focus")

let () =
  let f = Fuzzy.create () in
  let all = [| "aa"; "a"; "a" |] in
  let top k = try Fuzzy.top f ~k all = [| 1; 2; 0 |] with Invalid_argument _ -> false in
  check "top: oversized limit on fresh heap" (top (max_int / 2 + 1));
  check "top: max_int after reuse" (top max_int)

let () =
  let km = Keymap.create ~timeout:1. () in
  Keymap.bind km (k "g") "first";
  Keymap.bind km (k "g") "second";
  Keymap.bind km (k "g c") "chart";
  let names scope = List.map (fun (b : Keymap.binding) -> b.action) (Keymap.bindings km ~scope) in
  check "cheat sheet omits exact and prefix losers" (names [] = [ "first" ]);
  Keymap.bind km ~scope:"inner" (k "g g") "top";
  check "inner extension suppresses short key and lets sibling through" (names [ "inner" ] = [ "top"; "chart" ])

let () =
  let km = Keymap.create ~timeout:1. () in
  let r = Command.create ~keymap:km () in
  let register ?scope chords title =
    Command.register r (Command.make ?scope ~chords ~title "test" ignore)
  in
  register [ k "a" ] "original";
  let rejected f = match f () with () -> false | exception Invalid_argument _ -> true in
  check "reject partial registration" (rejected (fun () -> register [ k "b"; [] ] "replacement"));
  check "failed registration keeps command and keys"
    (match Command.search r "test" with
     | [| { command = { title = "original"; _ }; keys = [ seq ]; _ } |] -> Keymap.equal seq (k "a")
     | _ -> false);
  check "reject invalid scope" (rejected (fun () -> register ~scope:"*" [ k "b" ] "bad"));
  check "failed scope keeps keys" (Keymap.feed km ~scope:[] ~now:0. (key "a") = Fired "test");
  check "reject line breaks in names" (rejected (fun () -> Command.register r (Command.make "bad\nname" ignore)))

let () =
  let callback = ref ignore in
  let symbols _ ~limit:_ = !callback (); [| "BTC"; "BTCEUR" |] in
  let r = Command.create ~symbols () in
  Command.register r (Command.make "chart" ~args:[ arg "symbol" Symbol ] ignore);
  callback := (fun () -> Command.unregister r "chart"; ignore (Command.search r "x"));
  let c = Command.complete ~limit:1 r "chart bt" in
  check "nested search leaves symbol highlights intact" (c.values.(0).hits = [| 0; 1 |]);
  check "completion respects limit" (Array.length c.values = 1);
  check "unregistered during completion" (Command.search r "chart" = [||])

let () =
  let r = Command.create () and chosen = ref [] in
  let args = [ arg "interval" (Choice [| "1m"; "1M" |]) ] in
  Command.register r (Command.make ~args "chart" (fun vs -> chosen := vs));
  let first = (Command.complete r "chart 1M").values.(0).text in
  check "executing exact completion keeps the chosen case"
    (first = "1M" && Command.exec r ("chart " ^ first) = Ok () && !chosen = [ Choice "1M" ])

let () =
  let km = Keymap.create ~timeout:1. () in
  let rejected ?scope name keys =
    match Keymap.override km ?scope name keys with () -> false | exception Invalid_argument _ -> true
  in
  check "reject override lost as a comment" (rejected ~scope:"#desk" "test" [ k "a" ]);
  check "reject carriage return in override" (rejected "a\rb" []);
  check "reject empty action and empty sequence" (rejected "" [] && rejected "test" [ [] ]);
  check "rejections leave overrides untouched" (Keymap.save km = "")

(* Every short query and candidate, including ties and bytes that cannot
   be folded. Reuse the same scratch after matches and misses. *)
let () =
  let rec strings n =
    if n = 0 then [ "" ]
    else "" :: List.concat_map (fun s -> List.map (fun p -> p ^ s) [ "a"; "A"; "-"; "\255" ]) (strings (n - 1))
  in
  let f = Fuzzy.create () and candidates = strings 5 in
  List.iter
    (fun q ->
      Fuzzy.set_query f q;
      List.iter
        (fun c ->
          let score = Fuzzy.score f c in
          check "exhaustive score" (score = reference q c);
          if score > 0 then begin
            let pos = Fuzzy.positions f in
            check "exhaustive placement" (List.mem (Array.to_list pos) (placements q c 0 0));
            check "exhaustive optimal" (q = "" || placement c pos + (if prefix q c then 32 else 0) = score)
          end)
        candidates)
    (strings 3)

let () =
  let km = Keymap.create ~platform:Other ~timeout:1. () in
  Keymap.bind km (k "Mod-k c") "chart";
  Keymap.bind km ~scope:"watch" (k "Ctrl-k c") "close";
  Keymap.bind km (k "g g") "top";
  let feed scope now c = Keymap.feed km ~scope ~now c in
  check "Mod on Other" (feed [] 0. (key ~ctrl:true "k") = Pending);
  check "release Ctrl, change focus at timeout" (feed [ "watch" ] 1. (key "c") = Fired "close");
  check "repeat counts twice" (feed [] 2. (key "g") = Pending && feed [] 2. (key "g") = Fired "top");
  check "expired prefix" (feed [] 3. (key "g") = Pending && feed [] 4.1 (key "g") = Pending);
  let r = Command.create () and last = ref [] in
  let run vs = last := vs in
  Command.register r (Command.make "note" ~args:[ arg "text" Text ] run);
  Command.register r (Command.make "chart" ~args:[ arg "symbol" Symbol ] run);
  check "first command wins" (Command.exec r "note chart" = Ok () && !last = [ Text "chart" ]);
  check "literal quotes" (Command.exec r "note \"a  b\"" = Ok () && !last = [ Text "\"a  b\"" ])

(* The cheat sheet should list precisely the winners when each bound
   sequence is played from rest, with no intermediate firing. *)
let reachable =
  let open QCheck in
  let seq = Gen.(map (String.concat " ") (list_size (int_range 1 4) (oneof_list [ "a"; "b" ]))) in
  Test.make ~count:500 ~name:"keymap: bindings agree with replay"
    (make Gen.(list_size (int_range 1 20) (pair (oneof_list [ ""; "inner"; "outer" ]) seq)))
    (fun bindings ->
      let km = Keymap.create ~timeout:1. () and scope = [ "inner"; "outer" ] in
      List.iteri (fun i (scope, s) -> Keymap.bind km ~scope (k s) (string_of_int i)) bindings;
      let shown = Keymap.bindings km ~scope in
      let rec plays name = function
        | [] -> false
        | c :: rest ->
            match Keymap.feed km ~scope ~now:0. c with
            | Pending -> plays name rest
            | Fired winner -> rest = [] && winner = name
            | Unbound -> false
      in
      List.for_all (fun (b : Keymap.binding) ->
          Keymap.cancel km;
          List.mem b shown = plays b.action b.keys) (Keymap.all km))

let () =
  let props = QCheck_base_runner.run_tests [ round_trip; fz_subseq; fz_prefix; fz_top; fz_reference; feed_model; reachable ] in
  if !fails > 0 || props <> 0 then exit 1 else print_endline "keys: all checks passed"
