# Resync and Retry review

**Verdict.** I found no incorrect book at its published sequence for complete, correctly numbered absolute updates.
Use an adapter-level freshness check before lighting a live indicator. A complete historical image can still be stale.
The modules do not authenticate the stream, detect a quiet disconnect or serialize concurrent readers.

## Findings

1. **Medium, recovery policy** — [resync.ml:79](../../../src/md/resync.ml#L79) and
   [the image check](../../../src/md/resync.ml#L97).
   Queue 10, reject [12,11], then finish an in-flight image at 10. The minimum accepted sequence is still 10.
   The [reproducer](test_reversed.ml#L8) expects the book to stay hidden if the final ID 11 is trustworthy.
   This is a conservative safety requirement. The interface promises a request on a reversed range and the
   code does request one. It leaves the trustworthiness of either endpoint unspecified. If the end can be
   trusted, include it in the recovery floor. Otherwise require a fresh handoff and fence earlier responses
   in the adapter. Blindly trusting an arbitrary high malformed ID can block recovery indefinitely.
2. **Low, numerical contract** — [retry.ml:25](../../../src/md/retry.ml#L25) and
   [retry.mli:40](../../../src/md/retry.mli#L40). For base 2⁻¹⁰²², factor 2, attempt 1024, cap 8 and
   zero jitter, the [exact-power check](test_power.ml#L5) gets 3.9999999999998419 instead of 4 seconds.
   Dividing the exponent by three rounds it before exponentiation. Use integral exponent chunks and
   a remainder, or document the bounds relative to the computed floating-point delay. This has negligible
   scheduling impact and does not breach the hard cap.

## Protocols

Neither module names a venue. The mappings below are adapter designs based on the public protocols. In every case, isolate each product and feed, parse numbers losslessly before rebasing, serialize decoding and reading, and keep the display unavailable until the adapter has validated the handoff. Size the span for intermediate states as well as the final book.

| Feed | Adapter steps and limits |
|---|---|
| [Binance Spot diff depth](https://github.com/binance/binance-spot-api-docs/blob/master/web-socket-streams.md#how-to-manage-a-local-order-book-correctly) | 1. Subscribe and buffer, saving the first U. 2. Fetch REST depth at S. Refetch for S below the initial U, even though Resync would accept U−1. Discard u ≤ S and check the initial bridge per the guide. 3. Supply the snapshot and remaining [U,u] absolute levels with zero deletes. Restart on U > previous u + 1. The capped snapshot leaves unchanged outer levels unknown. Require complete coverage of the book being advertised. |
| [Binance USDⓈ-M futures](https://developers.binance.com/en/docs/products/derivatives-trading-usds-futures/websocket-market-streams/How-to-manage-a-local-order-book-correctly) | 1. Buffer externally and fetch the bounded image. 2. Discard u < S and require U ≤ S ≤ u. Keep u = S for chaining even though its sizes are covered. 3. Require each pu to equal the preceding u, otherwise restart. After validation, encode the bridge as S+1 through u if it advances, then pu+1 through u for advancing messages, or use local ordinals. Raw U adjacency cannot prove the pu link. Same partial-depth caveat. |
| [Coinbase Exchange full](https://docs.cdp.coinbase.com/exchange/websocket-feed/channels#full-channel) and [sequencing](https://docs.cdp.coinbase.com/exchange/websocket-feed/overview#sequence-numbers) | 1. Queue per product, get a level-3 snapshot, aggregate resting orders and publish that image at S. 2. Skip through S. Check +1 before mutating an external order-ID map. Rebuild on a gap. 3. Translate each event n to [n,n] with final price totals. Include empty commits for events without a book change, e.g. received or done for a nonresting order. Raw order events cannot be fed directly. |
| [OKX incremental books](https://www.okx.com/docs-v5/en/#order-book-trading-market-data-ws-order-book-channel) | 1. Start from the channel snapshot (prevSeqId = −1). 2. Verify predecessor equality before every update. Ignore matching empty repeats. Map 10→15 to [11,15] with absolute sizes. 3. Restart on a mismatch. For a linked maintenance decrease such as 15→3, reset and resubscribe or use strictly growing local ordinals throughout. A raw decrease would look late. The documented checksum for books is deprecated. |
| [Kraken v2 book](https://docs.kraken.com/exchange/api-reference/spot-websocket-v2/book) and [checksum guide](https://docs.kraken.com/exchange/guides/websockets/book-checksum-v2) | 1. Take the subscribed image. 2. Stage updates in wire order, including repeated prices, truncate to subscribed depth and preserve decimal precision. 3. Verify the top-ten CRC32 before display, resubscribe on mismatch. No sequence range exists. Synthetic counters cannot detect omissions, and CRC does not certify deeper levels. A separate validator and explicit removals for truncated rows are needed. |

## State transitions

W = waiting, S = synced, A = applying live, B = buffering, I = loading an image. Only S exposes a book. All accessors leave the state unchanged. A request increments wanted. Each new header first interrupts any writer, then follows the indicated header rule.

| Before | diff | snapshot | level | commit | reset |
|---|---|---|---|---|---|
| W | Late relative to queue → W, otherwise B. Hole or full message queue restarts at this diff. | Below floor → W and request, else clear and enter I | Ignore | Ignore | W |
| S | Late → S, contiguous or overlapping advance → A, hole → B and request | Ignore | Ignore | Ignore | W |
| A | Lose through pending, then W rule | Lose through pending, then W rule | Apply, stay A | Publish S | W |
| B | Lose through pending, then W rule | Lose through pending, then W rule | Append, stay B. Exhaustion loses through pending → W | Seal diff → W | W |
| I | Retain queue, then W rule | Retain queue, then W rule | Apply, stay I | Replay → S, or W on span loss | W |

* Losing through pending clears the queue and raises the minimum snapshot to at least the lost end. Interruptions request recovery. Invalid accepted levels interrupt and raise. A live or image span loss interrupts without raising. A malformed range from any state ends in W, clears the queue and counts a gap.
* A first range [a,b] needs a snapshot at least a−1 and at least the prior loss floor. Older snapshots request another. Newer images skip all covered diffs. A second image interrupts an open one, but once published even a newer image is ignored.
* Replay is synchronous. There is no replay-time gap transition. Enqueue checks adjacency, replaces the chain on holes, and records only increasing ends and level boundaries. Replay skips covered ends and applies the entire overlapping suffix. This proof depends on complete absolute updates for every touched price.
* Reset abandons writes, queue and floor and renews the request. Omit commit for a truncated message. On disconnect reset immediately, fence old traffic including REST callbacks and establish a fresh boundary. Never interleave decoders or let a stale commit close a new message.
* Staleness is tested before prev + 1 and min_int is guarded before first − 1. No sequence wraps are supported. At max_int only a reset and new base can advance. Compare counters by inequality before a full cycle. Rebase in wide arithmetic before converting to browser ints. Retry clamps negatives to zero and treats max_int as unlimited.

## Interface promises, read before the implementation

* One writer, one ordered, nonwrapping signed sequence space, complete messages only. The caller must fence old traffic on reset and never commit a truncated message. Reset before changing the sequence base.
* Start unsynced with wanted = 1. Read the supplied book and seq only when synced. A snapshot replaces the whole book, unless already synced or too old to cover missing updates. Replay later buffered ranges in order, even across a snapshot inside a range.
* Each diff gives final absolute sizes for **all** touched levels. Ignore late/duplicate ranges. Accept adjacency and overlap. Gaps and reversed ranges require recovery. A broken or full waiting chain restarts at the incoming diff. Level overflow loses the open diff too. Require coverage of lost updates.
* Hide in-place writes until commit. Stray payload/commit is harmless. A new header interrupts unfinished work and requests recovery. Invalid accepted levels raise and abort. Any dropped/evicted level prevents publication.
* wanted signals fetches, gaps counts breaks and malformed ranges, stale counts late/duplicate diffs, buffered counts complete queued diffs. Retry lost responses at source. Positive bounded capacities. Constant-time session operations except allocation, Depth work and replay.
* Retry is pure. Validate finite parameters, positive base <= cap, factor >= 1, jitter in [0,1], nonnegative limit. Clamp negative attempts and random input (NaN maps to zero). Cap exponential growth before subtractive jitter. Add to now with float semantics. Stop at the limit except max_int means unlimited.

### Questions left by the signatures

* What exact snapshot floor survives interruption, malformed ranges, reset or overlapping replacement of a full buffer? Can an outstanding response satisfy a newer request? What establishes freshness after reconnect?
* Does an ignored header count as unfinished? Are ignored payloads validated? Are repeated prices last-write-wins? When do counters change, especially after multiple failures in one message?
* Is "complete" historical at seq or caught up to the stream? How should a caller prove the initial stream boundary or handle partial-depth snapshots?
* Which rounding error is permitted for exponential growth near overflow, subnormals and full jitter? Does zero allocation include growth inside Depth?

### What the implementation resolves

* Ignored headers open no message. Stray payloads are ignored without validation. Repeated prices
  are applied in order. Even transient span loss prevents publication.
* wanted is a change signal. Interruption and rejection can each increment it on one header.
  A snapshot has no request ID and is judged by sequence alone. Reset reopens the entire ID space.
* Message exhaustion discards the old queue and keeps the new range. Its start minus one can
  suffice if it overlaps the old queue. Level exhaustion loses even the open range.
* The zero-allocation checks allow the underlying Depth ring to grow through Grow. Growth can
  still allocate on a new high-water span.

## Coverage and readability

Tracing the original native tests, Node checks and example on a temporary copy saw all 25 cells in the
table. Random execution of a cell does not establish its postconditions. In particular, reversed ranges
were only sent from S. The tests covered invalid prices in all three writers, but no negative buffered
size and no span eviction while loading an image. The existing randomized check runs after commits.
It does not check every intermediate header and level, and takes the reported sequence as its history index.

[The new model](test_history.ml) generates a full table of venue states for 1,000 deterministic streams of
80 deliveries. Each sequence can touch zero or many prices, repeatedly. It independently tracks the highest
required sequence since reset, checks size and side counts after every event if visible, and requires a
clean recovery at the end. Capacities are small, and bases span min_int, zero and max_int.
[Directed checks](test_recovery.ml) cover failure paths including a second hole, late data after an
interruption, buffer replacement, image eviction and malformed headers from every state.

The five states and the invariant above the implementation make the normal path easy to audit.
Keep the explicit ignored-header behavior and the no-wrap comparisons. Remove the duplicate price/size
predicate in Buffering by sharing a validator with Depth. Document the exception to the contribution
guide's unchanged-on-raise convention, since aborting on invalid levels prevents accidental publication.
Clarify that the mutable book must be read between calls under the same serialization as writes.
Keep the pure retry functions. Replace the exact floating-point promise or the fractional split.
Move the README's interview prompts out of the operational guide. Use the space for a reconnect example
that discards stale snapshot responses and checks the venue boundary.

## Mutation checks

I used private copies inside this checkout, with a local Md module re-exporting the same modules.
Each run changed one expression and restored it in a finally block. The baseline passed.
The original suite here means test_resync, test_retry, md_example and md_js, including the JS guard.
The unrelated test_md ran in the baseline. Random-test results describe these runs.

| Single change | Original suite |
|---|---|
| Resync 138, replay an end equal to the snapshot ID | Caught |
| Resync 34, permit zero level capacity | Missed |
| Resync 118, omit negative buffered-size validation | Missed |
| Resync 70, omit gap increments with queued messages | Missed |
| Resync 55, retain the previous floor on reset | Caught |
| Resync 150, request a snapshot instead of publishing a live commit | Caught |
| Resync 89, replace the previous loss floor with first − 1 | Missed |
| Resync 126, check span loss only for live updates | Missed |
| Resync 137, omit the last replayed diff | Caught |
| Retry 9, allow base zero | Caught |
| Retry 8, change default factor to 3 | Caught |
| Retry 32, give up strictly after limit | Caught |
| Retry 8, change default jitter to 0.4 | Caught |
| Retry 9, reject factor 1 | Caught |
| Retry 10, reject zero jitter | Missed |
| Retry 8, change default limit to zero | Caught |
| Retry 17, interpret attempt −1 as 1 | Missed |

The new passing tests caught all seven missed edits on a second set of copies. The loss-floor mutation
also failed the randomized oracle at seed 1, event 268, offset 32.

## Commands

From the checkout root, with the repository's release profile and lock, the normal targets passed.
The two diagnostic aliases fail independently as described above and are excluded from runtest.

```sh
scripts/build.sh @test/md/runtest @test/md/js/js @examples/runtest
scripts/build.sh @test/md/review/runtest
scripts/build.sh @test/md/review/runtest @test/md/review/review-reversed-range @test/md/review/review-retry-power
scripts/build.sh --force @test/md/runtest @test/md/js/js @examples/runtest
```

These additional targets existed only for the review and were removed after use.

```sh
scripts/build.sh @review_probe/tests/runtest @review_probe/tests/js/js
scripts/build.sh @review_coverage/tests/runtest @review_coverage/tests/js/js
scripts/build.sh @test/md/review/review-duration
scripts/build.sh @review_check/tests/runtest
```

The first pair ran a baseline and each single edit. The coverage pair was run twice. The initial
hash-table tracer triggered the JS bundle guard, so I replaced it with a fixed array and reran
successfully. The duration rule timed just the history test at 0.17 seconds. The final target ran
a baseline and each of the seven surviving mutations against the new checks.
