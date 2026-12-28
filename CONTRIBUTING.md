# Contributing

tradecaml is a kit of small libraries for people building trading terminals
and tools. [Scope](docs/scope.md) says what belongs in it: fundamentals a desk
would use as they are, not a catalogue. When in doubt, leave it out.

## A library is done when

- **Each public module has a small `.mli`**: what it is, the units and limits
  of every number, the cost of every function, what raises, and one example.
- **It has a program in [`examples/`](examples)** that asserts what it claims.
  The README's snippet is taken from it. `dune test` runs them all.
- **It is tested against a naive model.** Write the obvious slow version (a
  list, a `Map`), run random operations through both, and compare everything
  observable after every step. Cover the edges on purpose: empty, one element,
  growth, `max_int` and `min_int`, NaN and infinities, repeated and backward
  times.
- **It has a benchmark** in [`bench/`](bench) that prints time and words
  allocated per operation. Numbers in a README name the machine and the command
  that produced them.
- **Its README says what it does, how it works and what it doesn't do yet.**

## Code

- Write for an experienced OCaml reader. Short functions, one idea each, and
  names from the domain. Match the file you are in; lines run to about 120
  columns. No abbreviations that need a key, no cleverness without a benchmark.
- State a data structure's invariants once, at the top of the `.ml`. Comments
  say why, not what.
- **Every `unsafe_get` and `unsafe_set` rests on a stated invariant.** If you
  can't say in one sentence why the index is in range, use the checked version.
- **Hot paths are `[@zero_alloc]`**, promised in the `.mli`. Growth goes through
  [`Grow`](src/colstore/grow.mli). Any other `[@zero_alloc assume]` needs a
  comment that says why it is true. The check runs in release builds only.
- Floats crossing a call that may not be inlined are `float#`. Use other OxCaml
  features where they pay for themselves, and check them against
  [oxcaml.org](https://oxcaml.org) rather than memory.
- **Validate at the boundary, before changing any state.** A function that
  raises leaves its argument as it was.
- **`int` is 32 bits in the browser.** Say what each int's limit is. Compare
  before subtracting: `limit - lo` overflows when `limit` is `max_int`.
- Browser code links no polymorphic compare and no Printf (`scripts/bundle.sh`
  checks). Use `Int.min`, `Float.max` and friends, and `match` on variants.
- Libraries take data through plain values and small interfaces. Venues and
  file formats stay in `demo/`, `test/` and `bench/`.

## How the libraries fit together

Each library depends only on those before it.

```mermaid
graph LR
  pure --> colstore
  colstore --> downsample --> engine
  scale --> downsample
  colstore --> market --> ta --> engine
  scale --> market
  colstore --> md --> micro --> ui
  md --> market
  colstore --> table
  scale --> table
  colstore --> lob
  colstore --> hindsight --> ui
  hindsight --> blind
  colstore --> slice --> web
  scale --> slice
  colstore --> still --> web
  colstore --> profit --> web
  colstore --> working --> blind
  hindsight --> itch
  md --> itch
  pure --> cal --> fix
  colstore --> fix
  colstore --> handoff
  engine --> web
  ui --> web
  table --> web
  keys --> web
  web --> bonsai
  colstore --> stats
  cores
```

## Building

`scripts/build.sh`, `scripts/bundle.sh` and `scripts/bench.sh` are the only ways
to run a build, a test or a benchmark. They find the switch from any worktree
and take a machine-wide lock, so they may wait for another checkout; that is
expected. Don't call `dune` directly.

```sh
scripts/build.sh @src/lob/all @test/runtest   # just what you're working on
scripts/build.sh @runtest                     # every test
scripts/bench.sh lob_bench                    # a benchmark, with nothing else running
```
