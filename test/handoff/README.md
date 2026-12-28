# Checking the handoff

Run `scripts/build.sh @test/handoff/runtest --force </dev/null` to repeat the run.
The model tests, stress test and four typing tests use the real library. The
scheduler uses the same Ring and Latest sources with a replacement Mem.

## What was explored

The counts below are complete schedules after commuting independent steps,
including the marks used to observe call boundaries. Setup and draining run
in a fixed order on the same clocks. Each ring starts the concurrent part
with two push attempts racing three calls to next. Its rows have two fields.
The Latest reader polls twice while the writer publishes the listed keys.

| Scenario | Schedules | CPU seconds |
| --- | ---: | ---: |
| Ring 1 full | 754 | 0.0552 |
| Ring 1 empty | 810 | 0.0555 |
| Ring 2 full | 878 | 0.1374 |
| Ring 2 empty | 1,142 | 0.1358 |
| Ring 3 full (4 slots) | 554 | 0.2180 |
| Ring 3 empty (4 slots) | 1,142 | 0.1980 |
| Latest empty, publish 0 | 31 | 0.0014 |
| Latest with 0 pending, publish 0, 0, 0 | 798 | 0.1887 |
| Latest with 0 and 1 pending, publish 0, 1, 0 | 474 | 0.2053 |

All 6,583 passed. One warm run took 3.62 seconds wall time including the
build wrapper. The two-domain test took 0.043 seconds of that.

A valid publish must always succeed. At most one unread notification per key
can be queued. The reader can also hold one old notification after taking
its row, even if the writer queues that key again. This accounts for the
extra slot. Any exception from a valid publish fails the test.

## Faults tried on scratch copies

Each change was built separately and tested with the scheduler. All 18
compiled and all failed at run time.

| Change | First failure |
| --- | --- |
| Ring publishes count before copying | Ring 1 setup, word race |
| Release the row on entry to it | Ring 1 full, push succeeded without room |
| Use >= in full | Ring 1 setup, push rejected with room |
| Read the following slot | Ring 2 setup, wrong row |
| Copy one fewer field | Ring 1 setup, incomplete row |
| Never release the row | Ring 1 setup, push rejected with room |
| Refresh ready only when taken is zero | Ring 1 full, missed a row |
| Stop rounding at capacity minus one | Size limits, valid creation failed |
| Latest omits news on publication | First publication, word out of bounds |
| Size the notification ring at keys | One key, Ring.push raised full |
| Read slot zero regardless of exchange | One key, stale row |
| Enqueue even when news is set | One key, Ring.push raised full |
| Enqueue zero for every key | Two keys, wrong key |
| Skip notification for key one | Two keys, missing notification |
| Replace reader exchange with get then set | One key, missing notification |
| Writer keeps the slot it published | One key, word race |
| Exchange before copying the row | One key, word race |
| Reader and writer begin with the same slot | One key, word race |

## Contract boundaries

- Ring promises at least the requested room. The tests also check the
  implementation's power-of-two rounding. They count the current row until
  the next call, even when that call finds nothing.
- Latest says little about taking a second reader. We expect Invalid_argument
  as for Ring. During overlapping calls, the reader may see a concurrent
  publication. It must see at least the latest completed one for the returned
  key and cannot see one that starts after next returns.
- The interfaces do not specify numeric size ceilings. We test overflow
  against real storage and exact boundaries with a 64-word limit per buffer.
  The float tests expect bit preservation, including NaNs and signed zero.
- These finite runs assume the memory contract. They cannot establish
  correctness after counter overflow, for arbitrary histories, or on every
  hardware memory model. They do not measure asymptotic cost, prove progress
  or verify cache-line isolation. The real library keeps its compiler
  allocation checks. The typing tests cover ordinary portable closures.
