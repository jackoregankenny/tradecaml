[← everything in tradecaml](../../README.md#libraries)

# `handoff`: pass numbers between two cores

Send every trade to a trading rule, or just the latest prices to a screen. Neither core
has to wait for the other. Sending and reading rows use no locks and need no new memory.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.handoff` to
`libraries` in your `dune` file. It needs a native program, which is what `dune` builds
by default. It doesn’t work in a browser or in bytecode.

Open `Handoff`. In [this example](../../examples/handoff_example.ml), `q` writes quotes
(the best buy and sell prices) and `t` writes trades. The writer chooses to wait if the
trade queue is full.

```ocaml
Latest.set q 0 (price - 1); Latest.set q 1 (price + 1);
Latest.publish q instrument;
while Ring.full t do Domain.cpu_relax () done;
Ring.set t 0 instrument; Ring.set t 1 price; Ring.set t 2 3;
Ring.push t
```

After 100,000 updates, the reader can draw each stock once. Here’s the loop in outline.

```ocaml
let rec frame () =
  let instrument = Latest.next q in
  if instrument >= 0 then begin
    let bid = Latest.get q 0 and ask = Latest.get q 1 in
    ...
    frame ()
  end
```

| Name | What it does |
|---|---|
| [`Ring`](ring.mli) | Passes on every row in order, for trades, orders or a log |
| [`Latest`](latest.mli) | Keeps the newest row for each key, such as a stock number, and tells you which keys changed |

## If the reader falls behind

| | `Ring` | `Latest` |
|---|---|---|
| When the writer gets ahead | `full` tells it when there’s no room | New rows replace earlier ones for the same key |
| Space | The capacity you ask for, rounded up to a power of two | Three rows per key |

Choose a fixed number of fields per row. Each holds an `int` or a `float#`, a whole
number or a floating-point number. For anything else, send its position in an array that
never changes.

For a short wait, you can keep checking with `Domain.cpu_relax`. For a screen, check once
per frame. Limit how many keys you read per frame if the writer keeps going. A stock can
change again while you draw it.

## What the compiler checks

Share the `Ring.t` itself. On the core that will write, ask for `Ring.writer`. On the
other, ask for `Ring.reader`. Trying to use either end on a different core won’t compile.

```
Error: This value is "contended"
```

Use `Multicore`, `Domain.Safe` or [`Cores`](../cores/README.md) to start the other core.
The older `Domain.spawn` skips these checks and warns you. The compiler can’t tell apart
threads on the same core. **Use each end from just one thread.** If a signal handler
raises an exception during a call, stop using that end.

Both queues allow one writer and one reader. Asking for a second raises an exception.
For two readers, make two queues.

## How a row stays in one piece

`Ring` counts rows written and rows read. Each end changes only its own count. It checks
the other count only when it seems to have run out of rows or space.

In `Latest` the writer fills one row while the reader has another. To publish, the writer
swaps its row with the third in one step. The reader does the same to pick up the newest
row. Neither sees a half-written row. A key joins a `Ring` of changes only once until the
reader picks it up, so there’s always room.

## How it’s tested

The compiler can’t check that both ends stay off each other’s rows. We tell it by hand
that the shared memory is safe in [one file](mem.ml). All shared access goes through
this [private module](mem.mli).

[The tests](../../test/handoff/README.md) replace that file with pretend memory that can
pause either side before each step. They try every order of steps that matters for small
cases, 10,769 in all. Neither side may write a word the other could be using. Every result
must match what was sent. OCaml’s [memory rules](https://ocaml.org/manual/5.2/memorymodel.html)
give the same behaviour on hardware when there are no such clashes.

The tests caught all 18 mistakes put in on purpose. They don’t cover every case or test
the compiler. Longer tests run both queues on two real cores.

## Speed

Run `scripts/bench.sh bench_handoff`. These are the middle results of three runs on an
Apple M4 Pro on mains power. The [comparison](../../bench/bench_handoff.ml) uses a lock
(`Mutex`) around a queue, or around an array and a list of changes. Times are in
nanoseconds (ns) and microseconds (µs).

| | `handoff` | `Mutex` |
|---|---:|---:|
| `Ring`, rows of 4 fields, both sides flat out | 33 million/s | 5.8 million/s |
| One number across, half of there and back, median | 83 ns | 3.6 µs |
| The same, 99.9th percentile | 0.15 µs | 24 µs |
| `Latest`, publish one of 10,000 keys, read 120 times a second | 11 ns | 14 ns |
| `Latest`, publish while the reader never stops | 20 ns | 31 ns |
| `Latest`, read one key that changed | 25 ns | 260 ns |

The lock won one case. With one key and a reader that never stops, publishing took
24 ns with the lock and 57 ns without. The lock let the reader see only a fiftieth as
many updates.

`Ring` publishes each row with one write that the other core sees all at once. `Latest` swaps
the row into place and also queues its key if the reader hasn’t been told about it yet.
Sending groups of rows would save writes, but forgetting to send a group would leave its rows
unseen.
