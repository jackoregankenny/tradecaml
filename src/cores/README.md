[← all libraries](../../README.md#libraries)

# `cores` · `tradecaml.cores`

Run independent jobs on several cores and get the results back in order.
Native only: link `(libraries tradecaml.cores)`.

From [the example](../../examples/cores_example.ml), comparing strategies
against one recorded day, where `join` buys up to a position limit:

```ocaml
let day = record () in
let strategies = [|join 3; join 1; join 5|] in
let buy s = Blind.run day ~delay:0 ~post_only:true s in
let results = Cores.map ~cores:2 buy strategies in
assert (Array.map Blind.Result.position results = [|3; 1; 5|])
```

Each core takes the next job as it becomes free, so uneven jobs balance.

## What the compiler checks

A job can read anything that never changes, such as a
[`Blind.Day.t`](../blind/blind.mli), and keep mutable state of its own. It
can't update a shared ref or read an array someone else could be writing:
that is a type error, not a race to find later. The input array stays with the
caller, and the workers read an immutable copy.

## How many cores

`Cores.count ()` is how many there are, including the caller's. Ask for any
number. With one core, one job, or a `map` inside a job, the caller does all
the work.

On an M4 Pro (8 fast cores, 4 slow), `scripts/bench.sh cores_bench`:

| 200 strategies over 200,000 events | Time | Speed-up |
|---|---:|---:|
| 1 core | 424 ms | |
| 2 | 215 ms | 2.0 |
| 4 | 107 ms | 4.0 |
| 8 | 60 ms | 7.1 |

Handing out a job costs tens of nanoseconds, so jobs smaller than about a
microsecond belong in a plain loop.

## When a job fails

No new jobs start. Those already started finish, and then the caller raises
the exception of the first that failed, in input order. Turn on
`Printexc.record_backtrace` in the caller to keep the worker's trace.

`JOBS=2 scripts/build.sh @test/cores/runtest @examples/runtest` runs the tests.
