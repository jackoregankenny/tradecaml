[← everything in tradecaml](../../README.md#libraries)

# `cores`: run several jobs at once

Give it an array of independent jobs. It shares them between processor cores and gives you
the answers in the order you asked for them, even if some jobs take longer than others.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.cores` to
`libraries` in your `dune` file. It needs a native program, which is what `dune` builds
by default. It doesn’t work in a browser or in bytecode.

[This example](../../examples/cores_example.ml) tries three trading rules on the same
recorded day. Each `join` rule buys until it holds the amount you set.

```ocaml
let day = record () in
let strategies = [|join 3; join 1; join 5|] in
let buy s = Blind.run day ~delay:0 ~post_only:true s in
let results = Cores.map ~cores:2 buy strategies in
assert (Array.map Blind.Result.position results = [|3; 1; 5|])
```

| Name | What it does |
|---|---|
| [`Cores`](cores.mli) | Shares out the jobs with `map` and tells you how many cores you can use with `count` |

## How many cores to use

`Cores.count ()` includes the core you’re on. Ask for at least one. Each free core takes
the next job. You’ll get at most one core per job and at most `count ()` in all. If a
worker can’t start, the others share the work.

With one core, one job, or a `map` inside another job, your own core does everything.

## What the compiler checks

Jobs can read data that never changes, such as a recorded [day](../blind/blind.mli).
Each job can change its own data. Code that changes a shared variable or reads an array
another job could write to won’t compile. You keep the input array. The workers read a
copy they can’t change.

## When a job fails

No one takes another job. Jobs already under way finish. You get the exception from the
failed job that came first in the input. Turn on `Printexc.record_backtrace` in the caller
to see where in the worker it went wrong.

## Tests and speed

Run `JOBS=2 scripts/build.sh @test/cores/runtest @examples/runtest` for the tests.
Here’s how long `scripts/bench.sh cores_bench` took on an M4 Pro with eight fast
cores and four slower ones.

| 200 strategies over 200,000 events | Time | Speed-up |
|---|---:|---:|
| 1 core | 424 ms | |
| 2 | 215 ms | 2.0 |
| 4 | 107 ms | 4.0 |
| 8 | 60 ms | 7.1 |

Handing out a job takes tens of nanoseconds. If each job takes less than about a
microsecond, a millionth of a second, use a plain loop.
