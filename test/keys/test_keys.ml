(* Keymap, Fuzzy and Command: unit checks plus qcheck properties. *)
open Keys

let fails = ref 0

let check name ok =
  if not ok then begin
    incr fails;
    print_endline ("FAIL " ^ name)
  end

let k s = match Keymap.parse s with Some q -> q | None -> failwith ("parse " ^ s)
let key ?ctrl ?alt ?shift ?meta s = Option.get (Keymap.key ?ctrl ?alt ?shift ?meta s)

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
      ("-", "-"); ("Shift-?", "?"); ("esc", "Escape"); ("  g   g  ", "g g"); ("Mod-Shift-Enter", "Mod-Shift-Enter");
      ("f12", "F12"); ("Alt-é", "Alt-é") ];
  List.iter (fun s -> check ("reject " ^ s) (Option.is_none (Keymap.parse s)))
    [ ""; "Hyper-k"; "Ctrl-"; "F0"; "F36"; "Ctrl-Nope"; "ab" ];
  check "display mac" (String.equal (Keymap.to_string ~platform:Mac (k "Mod-k")) "Cmd-k");
  check "display other" (String.equal (Keymap.to_string ~platform:Other (k "Mod-k")) "Ctrl-k");
  check "event caps lock" (Keymap.equal [ key "K" ] (k "k"));
  check "event shift letter" (Keymap.equal [ key ~shift:true "K" ] (k "Shift-k"));
  check "event shift symbol" (Keymap.equal [ key ~shift:true "?" ] (k "?"));
  check "event space" (Keymap.equal [ key " " ] (k "Space"));
  check "event modifier alone" (Option.is_none (Keymap.key "Shift"))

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
      let s = k (String.concat " " parts) in
      match Keymap.parse (Keymap.to_string s) with Some s' -> Keymap.equal s s' | None -> false)

(* ---- Feeding ---- *)

let () =
  let km = Keymap.create ~platform:Mac ~timeout:1.0 ~name:Fun.id () in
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
  check "seq: pending keys" (Keymap.equal (Keymap.pending km) (k "g"));
  check "seq: g c fires" (fired "goto.chart" (feed 1.5 (key "c")));
  check "seq: reset after fire" (match Keymap.pending km with [] -> true | _ -> false);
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
  let names = List.map (fun (b : string Keymap.binding) -> b.action) (Keymap.bindings km ~scope:[ "ladder" ]) in
  check "bindings in ladder" (names = [ "ladder.buy"; "ladder.top"; "palette"; "goto.chart"; "goto.ladder" ]);
  let names = List.map (fun (b : string Keymap.binding) -> b.action) (Keymap.bindings km ~scope:[]) in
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
  let km = Keymap.create ~name:Fun.id () in
  Keymap.bind km (k "Mod-k") "palette";
  Keymap.bind km (k "Mod-w") "close";
  Keymap.bind km ~scope:"ladder" (k "c") "center";
  Keymap.override km "palette" [ k "Mod-p"; k "F1" ];
  Keymap.override km "close" [];
  Keymap.override km ~scope:"ladder" "center" [ k "c c" ];
  let saved = Keymap.save km in
  let km2 = Keymap.create ~name:Fun.id () in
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
  (* An override for an action that isn't bound yet waits for it. *)
  let km3 = Keymap.create ~name:Fun.id () in
  ignore (Keymap.load km3 "* later = x\n");
  Keymap.bind km3 (k "y") "later";
  check "override before bind" (String.equal (fired km3 0. (key "x")) "later" && String.equal (fired km3 0. (key "y")) "")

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
  let km = Keymap.create ~platform:Mac ~name:Fun.id () in
  Keymap.bind km (k "Mod-k") "palette";
  Keymap.bind km (k "g c") "chart";
  let blocked = List.filter (fun (b : string Keymap.binding) -> Option.is_some (Keymap.unreachable Keymap.xterm Other b.keys)) (Keymap.bindings km ~scope:[]) in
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

(* ---- Commands ---- *)

let () =
  let km = Keymap.create ~name:Fun.id () in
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
    | Interval { count; span } -> "ivl:" ^ string_of_int count ^ (match span with Min -> "m" | H -> "h" | _ -> "?")
    | Int i -> "int:" ^ string_of_int i
    | Float f -> "float:" ^ string_of_float f
    | Choice c -> "choice:" ^ c
    | Text t -> "text:" ^ t) vs in
  Command.register r
    (Command.make "chart" ~title:"Open chart"
       ~args:[ { Command.name = "symbol"; kind = Symbol; default = None }; { Command.name = "interval"; kind = Interval; default = Some (Command.Value.Interval { count = 1; span = Min }) } ]
       ~chords:[ k "Mod-Shift-c" ] (record "chart"));
  Command.register r
    (Command.make "split" ~title:"Split pane" ~args:[ { Command.name = "dir"; kind = Choice [| "left"; "right"; "up"; "down" |]; default = None } ] (record "split"));
  Command.register r (Command.make "ladder" ~title:"Open ladder" ~args:[ { Command.name = "symbol"; kind = Symbol; default = None } ] (record "ladder"));
  Command.register r (Command.make "note" ~args:[ { Command.name = "size"; kind = Int; default = None }; { Command.name = "text"; kind = Text; default = None } ] (record "note"));
  Command.register r (Command.make "layout.save" ~title:"Save layout" ~chords:[ k "Mod-s" ] (record "save"));
  let ok s = match Command.exec r s with Ok () -> true | Error e -> print_endline ("  " ^ s ^ ": " ^ e); false in
  let err s = match Command.exec r s with Ok () -> false | Error _ -> true in
  check "exec subject first" (ok "BTCUSDT chart 5m" && !last = [ "chart"; "sym:BTCUSDT"; "ivl:5m" ]);
  check "exec name first" (ok "chart ETHUSDT 1h" && !last = [ "chart"; "sym:ETHUSDT"; "ivl:1h" ]);
  check "exec default" (ok "chart SOLUSDT" && !last = [ "chart"; "sym:SOLUSDT"; "ivl:1m" ]);
  check "exec choice" (ok "split right" && !last = [ "split"; "choice:right" ]);
  check "exec choice case" (ok "split LEFT" && !last = [ "split"; "choice:left" ]);
  check "exec text" (ok "note 3 buy the  dip  " && !last = [ "note"; "int:3"; "text:buy the  dip" ]);
  check "exec bad interval" (err "chart BTCUSDT 5x");
  check "exec missing" (err "split");
  check "exec bad choice" (err "split r");
  check "exec extra" (err "split left now");
  check "exec unknown" (err "frobnicate");
  check "exec subject needs symbol-first" (err "BTCUSDT split left");
  (* Parsing. *)
  let p = Command.parse r "BTCUSDT chart 5" in
  check "parse completing interval"
    (match p.completing with Arg (1, { kind = Interval; _ }) -> p.start = 14 && String.equal p.prefix "5" | _ -> false);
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
  let labels s = Array.to_list (Array.map (fun (c : Command.candidate) -> c.text) (snd (Command.complete r s))) in
  check "complete intervals" (match labels "chart BTCUSDT 1" with "1s" :: _ -> true | _ -> false);
  check "complete choices" (labels "split " = [ "left"; "right"; "up"; "down" ]);
  check "complete choice fuzzy" (labels "split ri" = [ "right" ]);
  check "complete symbol arg" (match labels "ladder btc" with "BTCEUR" :: "BTCUSDT" :: _ -> true | l -> List.iter print_endline l; false);
  check "complete after subject: symbol-first only" (labels "BTCUSDT " = [ "chart"; "ladder" ]);
  check "complete name + symbols" (let l = labels "btc" in List.mem "BTCUSDT" l);
  check "complete int: none" (labels "note " = []);
  (* Recency: ran "note" last among these, so it ranks first with nothing typed. *)
  check "recency" (match labels "" with "note" :: "split" :: "chart" :: _ -> true | l -> print_endline (String.concat "," l); false);
  ignore (Command.invoke r "layout.save");
  check "invoke + recency" (match labels "" with "layout.save" :: _ -> true | _ -> false);
  check "invoke missing arg" (Result.is_error (Command.invoke r "split"));
  let _, cs = Command.complete r "save" in
  check "keys shown" (Array.exists (fun (c : Command.candidate) -> String.equal c.text "layout.save" && List.length c.keys = 1) cs);
  check "hits" (Array.exists (fun (c : Command.candidate) -> String.equal c.label "Save layout" && c.hits = [| 0; 1; 2; 3 |]) cs);
  (* Keymap integration. *)
  check "chords bound" (match Keymap.feed km ~scope:[] ~now:0. (key ~ctrl:true "s") with Fired "layout.save" -> true | _ -> false);
  Command.unregister r "layout.save";
  check "unregister unbinds" (match Keymap.feed km ~scope:[] ~now:0. (key ~ctrl:true "s") with Unbound -> true | _ -> false);
  check "unregister" (Result.is_error (Command.invoke r "layout.save") && List.length (labels "") = 4)

let () =
  let props = QCheck_base_runner.run_tests [ round_trip; fz_subseq; fz_prefix; fz_top ] in
  if !fails > 0 || props <> 0 then exit 1 else print_endline "keys: all checks passed"
