# Cores

Compare strategies against one recorded day. Each free domain takes the
next strategy. The results come back in the order you gave them.

Link `tradecaml.cores` in a native program. From
[the example](../../examples/cores_example.ml), where `join` buys up to a
position limit:

```ocaml
let day = record () in
let strategies = [|join 3; join 1; join 5|] in
let buy s = Blind.run day ~delay:0 ~post_only:true s in
let results = Cores.map ~cores:2 buy strategies in
assert (Array.map Blind.Result.position results = [|3; 1; 5|])
```

The compiler checks what crosses domains. A job can read a
[`Blind.Day.t`](../blind/blind.mli) and keep its own mutable state.
It cannot update a shared ref or read a captured mutable array. The
input array itself stays with the caller. Workers read an immutable copy.

`Cores.count ()` gives the number of domains available to `Multicore`.
Ask for any positive number. The caller counts as one. With one core,
one job or a map inside a job, the caller does all the work. For tiny
jobs the cost of starting threads and sharing out work can dominate.

A failure stops new claims. After the jobs already claimed finish, the
caller raises the exception from the lowest failed index. Enable
`Printexc.record_backtrace true` on the caller to keep the worker's trace.

Run `JOBS=2 scripts/build.sh @test/cores/runtest @examples/runtest` for the
tests and `scripts/bench.sh cores_bench` for the cost per job and speed-up.
