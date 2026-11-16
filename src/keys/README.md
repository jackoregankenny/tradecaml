[← all libraries](../../README.md#libraries)

# `keys` · `tradecaml.keys`

Key bindings, a fuzzy matcher and a command registry: what sits behind a
terminal's shortcuts, its Cmd-K palette and a Bloomberg-style command line.
It is headless: the caller turns its own key events (DOM or TTY) into
chords and passes a timestamp, and gets back what fired. It has no timers,
no renderer and no dependencies.

```ocaml
(* Symbols complete through the caller's own table. *)
let fz = Fuzzy.create () in
let symbols typed ~limit =
  Fuzzy.set_query fz typed;
  Array.map (fun i -> table.(i)) (Fuzzy.top fz ~k:limit table)
in
let interval =                                         (* Market.Interval, from tradecaml.market *)
  Command.Word { what = "an interval"; values = List.map Interval.label Interval.all;
                 valid = (fun s -> Option.is_some (Interval.of_label s)) } in
let km = Keymap.create ~platform:Mac ~timeout:1000. () in      (* DOM timestamps are in ms *)
let r = Command.create ~keymap:km ~symbols () in
Command.register r
  (Command.make "chart" ~title:"Open chart" ~chords:[ Keymap.parse_exn "Mod-Shift-c" ]
     ~args:[ { name = "symbol"; kind = Symbol; default = None };
             { name = "interval"; kind = interval; default = Some (Word "1m") } ]
     open_chart);
Command.exec r "BTCUSDT chart 5m";      (* Ok (): Symbol "BTCUSDT", Word "5m" *)
(Command.complete r "BTCUSDT chart 1").values;   (* "1m", "15m", "1H" *)
Command.search r "open ch";             (* the palette: "chart" first *)

(* The key loop: keys fire command names. *)
let on_keydown e =
  let chord = Keymap.key ~ctrl:e.ctrl ~alt:e.alt ~shift:e.shift ~meta:e.meta ~code:e.code e.key in
  match chord with
  | Some c when not (in_text_field () && Keymap.printable c) -> (
      match Keymap.feed km ~scope:(focus_scopes ()) ~now:e.time_stamp c with
      | Fired name -> ignore (Command.invoke r name)
      | Pending -> show_pending (Keymap.pending km ~now:e.time_stamp)
      | Unbound -> ())
  | _ -> ()
```

| Module | What it does |
|---|---|
| [`Keymap`](keymap.mli) | Chords (`Mod-k`, `Shift-ArrowUp`, `F8`) and sequences (`g c`) with `parse` and a canonical `to_string`. `Mod` is Cmd on macOS and Ctrl elsewhere. Bindings live in scopes that follow focus: `feed` takes the active scope stack, innermost first, and returns `Fired`, `Pending` or `Unbound`. A half-typed sequence times out against the caller's clock. `conflicts` reports two actions on the same keys and sequences shadowed by a shorter one. `unreachable` says why a terminal can't deliver a sequence, `bindings` lists what is reachable in a scope stack (for a cheat sheet, or a command's keys), `all` lists every binding with whether it is a default, the user's or a replaced default (for a settings screen), and the user's overrides are saved and loaded as plain text. `modifiers` and `key_name` draw keycaps; `printable` says which chords to skip while a text field has focus. |
| [`Fuzzy`](fuzzy.mli) | Subsequence matching, case-insensitive, under a scoring rule stated in full at the top of [`fuzzy.mli`](fuzzy.mli): points per character, a bonus for word starts and consecutive runs, a cost per gap, and a bonus for a whole-query prefix. `positions` gives the matched offsets for highlighting, and `top` finds the k best over a string table. |
| [`Command`](command.mli) | Argument kinds (`Symbol`, `Int`, `Float`, `Choice`, `Text`, and `Word` for one the caller defines, such as an interval), a registry that tools add to when they mount and remove from when they go (binding and unbinding their keys), and two ways in. `search` is the palette: the whole input against every name and title. `complete` is the command line: it says which argument is being typed and offers commands and values apart. Both rank by fuzzy score, then recency. The symbol comes first or after the name: `BTCUSDT chart 5m` and `chart BTCUSDT 5m` are the same. |

## How it works

- **Feeding keys.** For the keys typed so far, the innermost scope with a binding that equals or extends them decides. An exact match fires at once and a longer one leaves the sequence pending. So a ladder's `b` beats the workspace's `b` while the ladder has focus, and the workspace's `g c` still works through a ladder that only binds `g g`. A key that completes nothing ends the sequence, as in VS Code; it isn't retried on its own.
- **Letters and Shift.** Letters are stored lower case with Shift as a modifier, and the event's Shift flag decides, so Caps Lock doesn't change bindings. Other characters already include Shift (`?` is `?`), so `parse` rejects `Shift-1`: it is `!` on one layout and `+` on another. When parsing, `G` alone means Shift-g, but `Ctrl-K` is Ctrl-k, because that is how people write it.
- **Layouts.** With Ctrl, Alt or Meta held, a key the layout turned into something else falls back to the physical key (`KeyboardEvent.code`): Option-k on a Mac types `˚`, and Ctrl-с on a Russian layout is Ctrl-c. ASCII keys are taken as typed, so a Dvorak user's Ctrl-k is their k. AltGr arrives from a browser as Ctrl+Alt; the caller passes neither when `AltGraph` is held.
- **Terminals.** A `tty` record describes what a terminal sends: Super, the kitty protocol's disambiguation, Alt, modifiers on special keys, and the highest F-key. `xterm` and `kitty` are presets; anything else is a record update. Without the kitty protocol, Ctrl-i is Tab, Ctrl-m is Enter, Ctrl-[ is Escape, Ctrl-Shift-k arrives as Ctrl-k, and Cmd never arrives at all. That means a `Mod-k` table built for macOS is unreachable in a terminal on macOS, and `unreachable` says so.
- **Overrides.** These are kept apart from the defaults, so new defaults still arrive. One line per sequence, `scope action = keys`, with `*` for global and nothing after `=` to unbind. Actions are names, so an override can give keys to a command that has none by default.
- **Scoring.** Each matched character scores 16, and 8 more if it starts a word or follows the previous match. A gap of g characters costs g + 2, capped at 6, and a candidate that starts with the query gets 32 more. One character earns at most 24 and a prefix match at least 24m + 32, so an exact prefix always ranks first. The cap is below a word start's worth, so word initials beat a close scattered pair however far apart the words are (`oc`: `overview chart` 42, `focus` 40). The best placement is found by a dynamic programme over (query character, candidate position), like fzf's v2 algorithm, with each row filled left to right in one pass. A capped gap cost is the better of two running maxima: one charged 1 more per step, and the row's best so far charged the cap. Before the programme runs, a greedy forward and backward pass rejects non-matches in one scan of the candidate and narrows each row to the columns a match could use. A 256-byte class table makes the word-start test two loads.
- **The palette.** Each keystroke scores every command's name and title, sorts the matches by score, recency and name, and only then builds the winners: their highlight positions and their keys, from one read of the keymap.
- **No `Hashtbl`.** Even `Hashtbl.Make` over strings links polymorphic compare and the Printf runtime into the js_of_ocaml bundle (a test program using this library went from 138 KB to 299 KB of unminified JS with it), which `scripts/bundle.sh` forbids. Scopes and commands are few, so they are association lists. `Random` links them too, so the JS check below uses its own generator.

## OxCaml here

- `Fuzzy.score` and every function under it, and the top-k scan with its heap, are `[@zero_alloc]`, checked in release builds. Growing the scratch for a candidate longer than any before it is one `[@zero_alloc assume] [@inline never]` slow path. Drop the `int array` annotation from a heap helper and the build fails: an unannotated array might hold floats, and reading one would box.
- `Keymap` and `Command` run once per keystroke over tens or hundreds of entries, so they are plain OCaml, written for clarity.

## Tested and measured

- **Tests** ([test/keys/test_keys.ml](../../test/keys/test_keys.ml)): qcheck properties check that:
  - 2,000 random chord sequences survive `parse (to_string s)`;
  - over 5,000 random pairs, `score` and `positions` follow the rule, against a brute-force scorer over every placement;
  - over 5,000, a match exists exactly when the query is a subsequence, with valid positions;
  - over 5,000, an exact prefix outranks any non-prefix match;
  - over 300 random tables, `top` agrees with sorting every score;
  - over 1,000 random keymaps and key streams, `feed` agrees with a model written from the interface's description.

  Unit checks cover sequences, timeouts, cancel, scope precedence, the cheat sheet, conflicts, layouts, override save and load, the TTY rules, the palette, and command-line parsing, completion, recency and execution. Checks named `R1` to `R15` are the regressions from review.
- **In JS** ([test/keys/js](../../test/keys/js)): `dune build --root . --profile release @test/keys/js/js` compiles a small program with js_of_ocaml, fails if the bundle links polymorphic compare or Printf, and runs it under Node.
- **Benchmark** ([bench/keys_bench.ml](../../bench/keys_bench.ml)), on an M4 Pro, performance cores, release build. First, fuzzy top 20 over 100,000 synthetic tickers (`BTCUSDT`, `ETH-PERP`, `SOLUSD_240329`, `AAPL.O`), with 200 queries per length, half prefixes and half scattered:

  | Query length | Mean | p50 | p99 | Worst | Per symbol |
  |---|---|---|---|---|---|
  | 1 | 2.2 ms | 2.1 ms | 4.0 ms | 4.4 ms | 22 ns |
  | 2 | 2.1 ms | 2.0 ms | 2.9 ms | 2.9 ms | 21 ns |
  | 3 | 2.0 ms | 1.9 ms | 3.2 ms | 3.3 ms | 20 ns |
  | 4 | 2.0 ms | 1.9 ms | 2.5 ms | 2.6 ms | 20 ns |
  | 6 | 1.9 ms | 1.8 ms | 2.2 ms | 2.2 ms | 19 ns |
  | 8 | 1.8 ms | 1.7 ms | 2.0 ms | 2.0 ms | 18 ns |

  The cost is mostly the greedy pre-scan, which touches every symbol; the full programme runs only on matches. The scan allocates nothing: the 33 to 39 words a query shows are the compiled query, the 20-element result and the benchmark's own clock.

  Second, the realistic case: a palette of 3,000 titled commands, 300 with keys, typed one key at a time. `search` and `complete` take 0.27 to 0.42 ms per keystroke (worst 0.6 ms).

  Under Node the same code is slower: about 16 ms for a top 20 over 100,000, and 18 ms per keystroke for a 13-character search where all 3,000 titles match. js_of_ocaml compiles from bytecode, so none of the native inlining applies.

## Interview topics it exercises

Edit-distance-style dynamic programming and how to bound it, top-k with a
bounded heap, allocation-free inner loops, prefix-tree semantics without a
trie, input-event normalisation across platforms and terminals, and
keeping user configuration apart from defaults.

## Not yet

A scorer shaped for js_of_ocaml (see the Node numbers above), key-up events and held modifiers (as with hold-to-peek), a chord recorder
for a "press the new keys" settings UI, Unicode case folding in `Fuzzy`
(only ASCII is folded), and the palette and cheat-sheet widgets
themselves, which belong to the renderers.
