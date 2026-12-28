[← all libraries](../../README.md#libraries)

# `handoff` · `tradecaml.handoff`

Get numbers from one core to another without either waiting. `Ring` passes on every
row, in order: trades to a strategy. `Latest` passes on the newest row for each key and
says which keys changed: quotes to a screen. No locks, no allocation, and
[the compiler checks](#what-the-compiler-checks) that no other core uses either end.
Native only: link `(libraries tradecaml.handoff)`.

From [the example](../../examples/handoff_example.ml), the feed's side:

```ocaml
Latest.set q 0 (price - 1); Latest.set q 1 (price + 1);
Latest.publish q instrument;
while Ring.full t do Domain.cpu_relax () done;
Ring.set t 0 instrument; Ring.set t 1 price; Ring.set t 2 3;
Ring.push t
```

After a hundred thousand of those, this draws each instrument once:

```ocaml
let rec frame () =
  let instrument = Latest.next q in
  if instrument >= 0 then begin
    let bid = Latest.get q 0 and ask = Latest.get q 1 in
    ...
    frame ()
  end
```

## Which to use

| | `Ring` | `Latest` |
|---|---|---|
| The reader gets | Every row | The newest row of each key that changed |
| If the reader is slow | It fills up, and `full` tells the writer | It misses what was replaced in between |
| Space | The rows you ask for, up to the next power of two | Three rows a key |
| For | Trades, orders, a log | Quotes, positions, anything on a screen |

A row is a fixed number of fields, each an `int` or a `float#`. For something else, send
the position of it in an array that never changes.

Neither blocks, so waiting is up to you: spin with `Domain.cpu_relax` if it has to be
fast, or look once a frame. One writer and one reader each. For two readers, make two.

## What the compiler checks

`Ring.t` can go to any core, and there you ask it for `Ring.writer` or `Ring.reader`.
Those can't leave. Use one on another core and it doesn't compile:

```
Error: This value is "contended"
```

That needs `Multicore`, `Domain.Safe` or [`Cores`](../cores/README.md) to start the other
core. OCaml's older `Domain.spawn` checks nothing, and gives a warning that says so.
Threads on the same core aren't told apart either, so use each end from only one.

A second writer on the same ring raises, so there is never more than one of each.

What the compiler can't check is that the two ends never touch the same row at once. The
bytes they share are declared safe [by hand](mem.ml), and everything shared goes through
that one file. So the tests check it.

## How it works

`Ring` is an array of rows and two counts, the rows written and the rows read. Each end
moves only its own count, and looks at the other's only when it seems to have run out.

`Latest` keeps three rows a key. The writer fills one in, the reader reads another, and
the third lies between them. To publish, the writer swaps its own for that one in a single
step, and to see the newest, so does the reader. Each always has a row to itself, so the
writer never waits and the reader never sees half a row. A key goes into a `Ring` of
changed keys only if the reader had seen all there was, so it waits there at most once
and there is always room.

## How it's tested

[The tests](../../test/handoff/README.md) compile these same two files against a pretend
memory that can stop either side before each step. Then they run small cases in every
order that could make a difference, 10,769 in all. In each, no word may be written while
the other side could be using it, and what arrives must be what was sent. A program with no such
clashes behaves the same on real hardware as it does there, by OCaml's
[memory model](https://ocaml.org/manual/5.2/memorymodel.html). It caught all 18 mistakes
put in on purpose, which are listed there. Longer runs go through both on two real cores.

That covers small cases, not every case. Nor does it cover the compiler.

## Measurements

`scripts/bench.sh bench_handoff` on an Apple M4 Pro on mains power, middle of three runs.
The [benchmark](../../bench/bench_handoff.ml) does the same jobs with a `Mutex`, around a
`Queue` or an array with a list of what changed.

| | `handoff` | `Mutex` |
|---|---:|---:|
| `Ring`, rows of 4 fields, both sides flat out | 33 million/s | 5.8 million/s |
| One number across, half of there and back, median | 83 ns | 3.6 µs |
| The same, 99.9th percentile | 0.15 µs | 24 µs |
| `Latest`, publish one of 10,000 keys, read 120 times a second | 11 ns | 14 ns |
| `Latest`, publish while the reader never stops | 20 ns | 31 ns |
| `Latest`, read one key that changed | 25 ns | 260 ns |

Neither side allocates. The lock publishes faster in one case, a single key with a reader
that never stops: 24 ns against 57. It does so by hardly letting the reader in, which gets
a fiftieth of the updates.

Every row costs one atomic write. Sending them off in batches would save some of those,
but a row somebody forgot to send off would sit there unseen.
