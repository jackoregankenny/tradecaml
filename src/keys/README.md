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
  (Command.make "chart" ~title:"Open chart" ~chords:[ Keymap.parse_exn "Mod-Shift-c" ]
     ~args:[ Command.arg "symbol" Symbol; Command.arg "interval" Interval ] open_chart);
Command.exec r "BTCUSDT chart 5m";               (* Ok (): Symbol "BTCUSDT", 5 minutes *)
Command.complete r "BTCUSDT chart 1"             (* "1s", "1m", "15m", "1h", ... *)
```

| Module | What it does |
|---|---|
| [`Keymap`](keymap.mli) | Chords (`Mod-k`, `Shift-ArrowUp`, `F8`) and sequences (`g c`) with `parse` and a canonical `to_string`. `Mod` is Cmd on macOS and Ctrl elsewhere. Bindings live in scopes that follow focus: `feed` takes the active scope stack, innermost first, and returns `Fired`, `Pending` or `Unbound`. A half-typed sequence times out against the caller's clock. `conflicts` reports two actions on the same keys and sequences shadowed by a shorter one. `unreachable` says which chords a terminal can't deliver, `bindings` lists a scope for a cheat sheet, and the user's overrides are saved and loaded as plain text. |
| [`Fuzzy`](fuzzy.mli) | Subsequence matching, case-insensitive, with bonuses for word starts, consecutive runs and a whole-query prefix. Scoring gives the matched positions for highlighting, and `top` finds the k best over a string table. |
| [`Command`](command.mli) | Argument kinds (`Symbol`, `Interval`, `Int`, `Float`, `Choice`, `Text`), a registry that tools add to when they mount and remove from when they go (binding and unbinding their keys), ranked completion (fuzzy, then recency), and a parser that says which argument is being typed and its kind. The symbol comes first or after the name: `BTCUSDT chart 5m` and `chart BTCUSDT 5m` are the same. |

## How it works

- **Feeding keys.** For the keys typed so far, the innermost scope with a binding that equals or extends them decides. An exact match fires at once and a longer one leaves the sequence pending. So a ladder's `b` beats the workspace's `b` while the ladder has focus, and the workspace's `g c` still works through a ladder that only binds `g g`. A key that completes nothing ends the sequence, as in VS Code; it isn't retried on its own.
- **Letters and Shift.** Letters are stored lower case with Shift as a modifier, and the event's Shift flag decides, so Caps Lock doesn't change bindings. Other characters already include Shift (`?` is `?`, not `Shift-/`). When parsing, `G` alone means Shift-g, but `Ctrl-K` is Ctrl-k, because that is how people write it.
- **Terminals.** A `tty` record describes what a terminal sends: Super, the kitty protocol's disambiguation, Alt, modifiers on special keys, and the highest F-key. `xterm`, `vt100` and `kitty` are presets. Without the kitty protocol, Ctrl-i is Tab, Ctrl-m is Enter, Ctrl-[ is Escape, Ctrl-Shift-k arrives as Ctrl-k, and Cmd never arrives at all. That means a `Mod-k` table built for macOS is unreachable in a terminal on macOS, and `unreachable_bindings` says so.
- **Overrides.** These are kept apart from the defaults, so new defaults still arrive. One line per sequence, `scope action = keys`, with `*` for global and nothing after `=` to unbind. An override for an action that isn't registered yet waits for it, as with a tool that hasn't been mounted.
- **Scoring.** This is a dynamic programme over (query character, candidate position), like fzf's v2 algorithm. Each matched character scores 16, plus 10 at the start of the string, 8 after a separator, 7 at a lower-to-upper change and 4 where digits begin. A character that follows the previous match gets at least 8. A gap costs 3 plus 1 per extra character, and characters before the first match cost 1 each, up to 8. Before the programme runs, a greedy forward and backward pass rejects non-matches in one scan and narrows each row to the columns a match could use. A candidate that starts with the query gets +32, more than a scattered match can gain, so an exact prefix always ranks first.
- **No `Hashtbl`.** Even `Hashtbl.Make` over strings links polymorphic compare and the Printf runtime into the js_of_ocaml bundle (a test program using this library went from 138 KB to 299 KB of unminified JS with it), which `scripts/bundle.sh` forbids. Scopes and commands are few, so they are association lists.

## OxCaml here

- `Fuzzy.score`, `Fuzzy.pos` and the top-k scan (heap included) are `[@zero_alloc]`, checked in release builds. Growing the scratch for a candidate longer than any before it is one `[@zero_alloc assume] [@inline never]` slow path. Making `worse` polymorphic (dropping its `int` annotations) fails the build: the checker sees `caml_lessthan`.
- `Keymap` and `Command` run once per keystroke over tens or hundreds of entries, so they are plain OCaml, written for clarity.

## Tested and measured

- **Tests** ([test/keys/test_keys.ml](../../test/keys/test_keys.ml)): qcheck properties check that 2,000 random chord sequences survive `parse (to_string s)`. Over 5,000 random pairs they check that a match exists if and only if the query is a subsequence of the candidate, and that positions are in range, strictly increasing and on matching characters. Over another 5,000 they check that an exact prefix outranks any non-prefix match, and over 300 random tables that `top` agrees with sorting every score. Unit checks cover sequences, timeouts, cancel, scope precedence, the cheat sheet, both kinds of conflict, unbinding, override save, load (with bad lines) and reset, the TTY rules, and command-line parsing, completion, recency and execution.
- **Benchmark** ([bench/keys_bench.ml](../../bench/keys_bench.ml)): fuzzy top 20 over 100,000 synthetic tickers (`BTCUSDT`, `ETH-PERP`, `SOLUSD_240329`, `AAPL.O`), with 200 queries per length, half prefixes and half scattered. Run on an M4 Pro, performance cores, release build.

  | Query length | Mean | p50 | p99 | Worst | Per symbol |
  |---|---|---|---|---|---|
  | 1 | 3.3 ms | 3.2 ms | 4.0 ms | 4.1 ms | 33 ns |
  | 2 | 3.1 ms | 3.0 ms | 4.5 ms | 4.6 ms | 31 ns |
  | 3 | 3.0 ms | 2.9 ms | 4.9 ms | 5.0 ms | 30 ns |
  | 4 | 2.9 ms | 2.9 ms | 3.8 ms | 3.8 ms | 29 ns |
  | 6 | 2.8 ms | 2.8 ms | 3.2 ms | 3.3 ms | 28 ns |
  | 8 | 2.6 ms | 2.6 ms | 2.9 ms | 3.0 ms | 26 ns |

  That is well inside a frame on every keystroke. The cost is mostly the greedy pre-scan, which touches every symbol; the full programme runs only on matches. The scan allocates nothing. The 10 to 27 words a query shows are the compiled query, the result array and the benchmark's own clock.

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
