[← everything in tradecaml](../../README.md#libraries)

# `keys`: keyboard shortcuts and a command bar

Turn key presses into commands, find a command from a few letters, or complete a stock
code as someone types. You supply the keys and the time and draw the results. It works
in a terminal or a browser, with no timers or extra libraries.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.keys` to
`libraries` in your `dune` file.

Start with [a runnable shortcut](../../examples/keys_example.ml). Here’s how to add
arguments and search. Open `Keys` and supply your own symbol table, chart action and key
event handlers. `Interval` comes from [`tradecaml.market`](../market/README.md).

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
      | Fired name -> (
          match Command.invoke r name with
          | Ok () -> ()
          | Error _ -> open_command_bar name)            (* "chart" still needs a symbol *)
      | Pending -> show_pending (Keymap.pending km ~now:e.time_stamp)
      | Unbound -> ())
  | _ -> ()
```

| Name | What it does |
|---|---|
| [`Keymap`](keymap.mli) | Matches a key combination or sequence to an action, taking account of which control has focus |
| [`Fuzzy`](fuzzy.mli) | Finds names containing the letters you typed in order and tells you where to highlight them |
| [`Command`](command.mli) | Keeps commands, their arguments and shortcuts together, and runs them by name |

## Add a command

Register it when the control appears and remove it when it goes. If you gave `create` a
keymap, the command’s own shortcuts come and go with it. Shortcuts the user set stay.
Arguments can be a stock code (`Symbol`), `Int`, `Float`, `Choice`, `Text` or a `Word` you
define. `BTCUSDT chart 5m` and `chart BTCUSDT 5m` mean the same thing.

| Call | What you get |
|---|---|
| `search` | Matches for the whole input against names and titles, with highlights and shortcuts |
| `complete` | The argument being typed, with separate suggestions for commands and values |
| `Fuzzy.top` | Positions of the best `k` names in your array |
| `Fuzzy.positions` | Byte positions to highlight within one name |

Both searches prefer better matches, then recent commands. `search` breaks remaining
ties by name. For a ready-made browser control use [`Palette_view`](../web/README.md#a-command-bar).

## Decide which shortcut wins

Use `parse` to read a shortcut and `to_string` to write it consistently. `Mod` means Cmd
on a Mac and Ctrl elsewhere. Pass `feed` the time and a list of scopes, the controls
that can handle the key, innermost first.

| Result | What happened |
|---|---|
| `Fired` | An exact match gives you the action name. `Command.invoke` runs it if every argument has a default. Otherwise ask for what’s missing |
| `Pending` | The keys so far start a longer sequence. Your clock sets the timeout |
| `Unbound` | Nothing matches. The sequence ends without trying the last key again |

The first scope with an exact or longer match wins. A price ladder’s `b` beats the
page’s `b` while the ladder has focus. If the ladder only has `g g`, the page’s `g c`
still works. Skip `printable` keys in text fields.

| To show or change shortcuts | Use |
|---|---|
| Key labels | `modifiers` and `key_name` |
| Keys that work in the current scopes | `bindings` |
| Defaults, user settings and replaced defaults | `all` |
| Duplicate shortcuts or sequences hidden by a shorter one | `conflicts` |
| Why a terminal can’t send a shortcut | `unreachable` |

Save user changes separately so new defaults still arrive. Use one line per sequence,
`scope action = keys`. Use `*` for the whole app. Leave the right side blank to remove a
shortcut. You can give keys to any named action, even one with no default.

## Keyboard layouts and terminals

| Key | How it reads |
|---|---|
| `G` alone, `Ctrl-K` | Shift-g and Ctrl-k. The Shift flag decides for letters, so Caps Lock has no effect |
| `?` or `!` | Use the character itself. `Shift-1` is rejected because it can mean `!` or `+` |
| Ctrl, Alt or Meta with a changed character | Falls back to the physical `KeyboardEvent.code` for non-ASCII input, such as Mac Option-k (`˚`) or Russian Ctrl-с. ASCII stays as typed, including Dvorak Ctrl-k |
| AltGr | Browsers may send Ctrl and Alt together. Pass neither when `AltGraph` is held |

Start with `xterm` or `kitty`. The `tty` settings describe Super, whether the terminal can
distinguish similar keys, Alt, modifiers on special keys and the highest function key.
With `xterm`, Ctrl-i arrives as Tab, Ctrl-m as Enter, Ctrl-[ as Escape and Ctrl-Shift-k as
Ctrl-k. A Mac’s `Mod-k` uses Cmd, so it needs a terminal that sends Super keys.

There’s no key release, hold-to-preview, shortcut recorder or shortcut list widget.

## How names rank

Use ASCII names. Only ASCII ignores case. Matching works on bytes, so a non-ASCII
character can match pieces of different characters. Byte positions match JavaScript
string positions only for ASCII.

| Match | Points |
|---|---:|
| Each character | 16 |
| Starts a word or follows the last match directly | +8 |
| Gap of `g` characters | Subtract `g + 2`, at most 6 |
| Whole query at the start | +32 |

The best placement wins. A match at the start always beats a scattered one. A word
start earns more than any gap costs, so `oc` scores 42 for `overview chart` and 40 for
`focus`. [The full rule](fuzzy.mli).

## Tests and speed

[The tests](../../test/keys/test_keys.ml) compare against simple versions that try every
placement, sort every score or follow the shortcut rules step by step.

| Random cases | Check |
|---|---|
| 2,000 sequences | Write and read back the same keys |
| 5,000 pairs each | Scores and highlights, letters in order, and matches at the start winning |
| 300 tables | Best matches agree with a full sort |
| 1,000 keymaps and key streams | Same actions as the simple version |

Fixed cases cover shortcuts, layouts, terminals, settings, commands and 15 past problems.
`scripts/build.sh @test/keys/js/js` runs [the Node check](../../test/keys/js). It also
checks that the JavaScript leaves out `Printf` and OCaml’s general comparison code.
Using `Hashtbl` brought them in and took a test file from 138 KB to 299 KB before shrinking.

Run `scripts/bench.sh keys_bench`. On the fast cores of an M4 Pro, the
[release build](../../bench/keys_bench.ml) found the best 20 of 100,000 made-up codes
such as `BTCUSDT` and `AAPL.O`. Each length had 200 searches, half at the start and half
scattered. Half the searches finished by p50 and 99% by p99.

| Query length | Mean | p50 | p99 | Worst | Per symbol |
|---|---|---|---|---|---|
| 1 | 2.2 ms | 2.1 ms | 4.0 ms | 4.4 ms | 22 ns |
| 2 | 2.1 ms | 2.0 ms | 2.9 ms | 2.9 ms | 21 ns |
| 3 | 2.0 ms | 1.9 ms | 3.2 ms | 3.3 ms | 20 ns |
| 4 | 2.0 ms | 1.9 ms | 2.5 ms | 2.6 ms | 20 ns |
| 6 | 1.9 ms | 1.8 ms | 2.2 ms | 2.2 ms | 19 ns |
| 8 | 1.8 ms | 1.7 ms | 2.0 ms | 2.0 ms | 18 ns |

Most time goes on checking each name for a possible match. Only matches need full
scoring. The scan uses no new memory once it has space for the longest name. The query,
results and clock use 33 to 39 words per search.

With 3,000 titled commands, 300 with shortcuts, `search` and `complete` took 0.27 to
0.42 ms per key, at worst 0.6 ms. The JavaScript version lacks the native compiler’s
shortcuts. In Node the best 20 took about 16 ms. A 13-character search matching all
3,000 titles took 18 ms per key.
