[← all libraries](../../README.md#libraries)

# `keys` · `tradecaml.keys`

Key bindings, a fuzzy matcher and a command registry: what sits behind a
terminal's shortcuts, its Cmd-K palette and a Bloomberg-style command line.
It is headless: the caller turns its own key events (DOM or TTY) into
chords and passes a timestamp, and gets back what fired. It has no timers,
no renderer and no dependencies.

```ocaml
let km = Keymap.create ~platform:Mac ~name:Fun.id () in
let r = Command.create ~keymap:km ~symbols () in
Command.register r
  (Command.make "chart" ~title:"Open chart" ~chords:(Option.to_list (Keymap.parse "Mod-Shift-c"))
     ~args:[ { name = "symbol"; kind = Symbol; default = None };
             { name = "interval"; kind = Interval; default = None } ]
     open_chart);
Command.exec r "BTCUSDT chart 5m";               (* Ok (): Symbol "BTCUSDT", 5 minutes *)
Command.complete r "BTCUSDT chart 1"             (* "1s", "1m", "15m", "1h", ... *)
```

| Module | What it does |
|---|---|
| [`Keymap`](keymap.mli) | Chords (`Mod-k`, `Shift-ArrowUp`, `F8`) and sequences (`g c`) with `parse` and a canonical `to_string`. `Mod` is Cmd on macOS and Ctrl elsewhere. Bindings live in scopes that follow focus: `feed` takes the active scope stack, innermost first, and returns `Fired`, `Pending` or `Unbound`. A half-typed sequence times out against the caller's clock. `conflicts` reports two actions on the same keys and sequences shadowed by a shorter one. `unreachable` says why a terminal can't deliver a sequence, `bindings` lists what is reachable in a scope stack (for a cheat sheet, or a command's keys), and the user's overrides are saved and loaded as plain text. |
| [`Fuzzy`](fuzzy.mli) | Subsequence matching, case-insensitive, under a scoring rule stated in full at the top of [`fuzzy.mli`](fuzzy.mli): points per character, a bonus for word starts and consecutive runs, a cost per gap, and a bonus for a whole-query prefix. `positions` gives the matched offsets for highlighting, and `top` finds the k best over a string table. |
| [`Command`](command.mli) | Argument kinds (`Symbol`, `Interval`, `Int`, `Float`, `Choice`, `Text`), a registry that tools add to when they mount and remove from when they go (binding and unbinding their keys), ranked completion (fuzzy, then recency), and a parser that says which argument is being typed and its kind. The symbol comes first or after the name: `BTCUSDT chart 5m` and `chart BTCUSDT 5m` are the same. |

## How it works

- **Feeding keys.** For the keys typed so far, the innermost scope with a binding that equals or extends them decides. An exact match fires at once and a longer one leaves the sequence pending. So a ladder's `b` beats the workspace's `b` while the ladder has focus, and the workspace's `g c` still works through a ladder that only binds `g g`. A key that completes nothing ends the sequence, as in VS Code; it isn't retried on its own.
- **Letters and Shift.** Letters are stored lower case with Shift as a modifier, and the event's Shift flag decides, so Caps Lock doesn't change bindings. Other characters already include Shift (`?` is `?`, not `Shift-/`). When parsing, `G` alone means Shift-g, but `Ctrl-K` is Ctrl-k, because that is how people write it.
- **Terminals.** A `tty` record describes what a terminal sends: Super, the kitty protocol's disambiguation, Alt, modifiers on special keys, and the highest F-key. `xterm` and `kitty` are presets; anything else is a record update. Without the kitty protocol, Ctrl-i is Tab, Ctrl-m is Enter, Ctrl-[ is Escape, Ctrl-Shift-k arrives as Ctrl-k, and Cmd never arrives at all. That means a `Mod-k` table built for macOS is unreachable in a terminal on macOS, and `unreachable` says so.
- **Overrides.** These are kept apart from the defaults, so new defaults still arrive. One line per sequence, `scope action = keys`, with `*` for global and nothing after `=` to unbind. An override for an action that isn't registered yet waits for it, as with a tool that hasn't been mounted.
- **Scoring.** Each matched character scores 16, and 8 more if it starts a word or follows the previous match. A gap of g characters costs g + 2, and a candidate that starts with the query gets 32 more. One character earns at most 24 and a prefix match at least 24m + 32, so an exact prefix always ranks first. The best placement is found by a dynamic programme over (query character, candidate position), like fzf's v2 algorithm, with each row filled left to right in one pass: the best way to have left a gap is carried along and charged 1 per step. Before the programme runs, a greedy forward and backward pass rejects non-matches in one scan of the candidate and narrows each row to the columns a match could use. A 256-byte class table makes the word-start test two loads.
- **No `Hashtbl`.** Even `Hashtbl.Make` over strings links polymorphic compare and the Printf runtime into the js_of_ocaml bundle (a test program using this library went from 138 KB to 299 KB of unminified JS with it), which `scripts/bundle.sh` forbids. Scopes and commands are few, so they are association lists.

## OxCaml here

- `Fuzzy.score` and every function under it, and the top-k scan with its heap, are `[@zero_alloc]`, checked in release builds. Growing the scratch for a candidate longer than any before it is one `[@zero_alloc assume] [@inline never]` slow path. Drop the `int array` annotation from a heap helper and the build fails: an unannotated array might hold floats, and reading one would box.
- `Keymap` and `Command` run once per keystroke over tens or hundreds of entries, so they are plain OCaml, written for clarity.

## Tested and measured

- **Tests** ([test/keys/test_keys.ml](../../test/keys/test_keys.ml)): qcheck properties check that 2,000 random chord sequences survive `parse (to_string s)`. Over 5,000 random pairs they check that a match exists if and only if the query is a subsequence of the candidate, and that positions are in range, strictly increasing and on matching characters. Over another 5,000 they check that an exact prefix outranks any non-prefix match, and over 300 random tables that `top` agrees with sorting every score. Unit checks cover sequences, timeouts, cancel, scope precedence, the cheat sheet, both kinds of conflict, unbinding, override save and load (with bad lines, and an override that waits for its action), the TTY rules, and command-line parsing, completion, recency and execution.
- **Benchmark** ([bench/keys_bench.ml](../../bench/keys_bench.ml)): fuzzy top 20 over 100,000 synthetic tickers (`BTCUSDT`, `ETH-PERP`, `SOLUSD_240329`, `AAPL.O`), with 200 queries per length, half prefixes and half scattered. Run on an M4 Pro, performance cores, release build.

  | Query length | Mean | p50 | p99 | Worst | Per symbol |
  |---|---|---|---|---|---|
  | 1 | 2.1 ms | 2.1 ms | 2.6 ms | 2.6 ms | 21 ns |
  | 2 | 2.1 ms | 2.0 ms | 3.0 ms | 3.0 ms | 21 ns |
  | 3 | 2.0 ms | 1.9 ms | 3.2 ms | 3.2 ms | 20 ns |
  | 4 | 2.0 ms | 1.9 ms | 2.6 ms | 2.7 ms | 20 ns |
  | 6 | 1.9 ms | 1.9 ms | 2.2 ms | 2.2 ms | 19 ns |
  | 8 | 1.8 ms | 1.7 ms | 2.5 ms | 2.6 ms | 18 ns |

  That is well inside a frame on every keystroke. The cost is mostly the greedy pre-scan, which touches every symbol; the full programme runs only on matches. The scan allocates nothing: the 33 to 39 words a query shows are the compiled query, the 20-element result and the benchmark's own clock.

## Interview topics it exercises

Edit-distance-style dynamic programming and how to bound it, top-k with a
bounded heap, allocation-free inner loops, prefix-tree semantics without a
trie, input-event normalisation across platforms and terminals, and
keeping user configuration apart from defaults.

## Not yet

Key-up events and held modifiers (as with hold-to-peek), a chord recorder
for a "press the new keys" settings UI, Unicode case folding in `Fuzzy`
(only ASCII is folded), and the palette and cheat-sheet widgets
themselves, which belong to the renderers.
