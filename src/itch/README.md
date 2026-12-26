[← all libraries](../../README.md#libraries)

# `itch` · `tradecaml.itch`

Read Nasdaq TotalView-ITCH 5.0 daily files in place. Link
`(libraries tradecaml.itch)` directly in a native executable on a 64-bit
host. The browser umbrella excludes this decoder.

[Example](../../examples/itch_example.ml), beginning with a single add:

```ocaml
let () =
  (* A, locate 7, timestamp 42 ns. Order 9 bids for 100 shares at $12.34. *)
  let frame =
    "\x00\x24A\x00\x07\x00\x00\x00\x00\x00\x00\x00\x2a\
     \x00\x00\x00\x00\x00\x00\x00\x09B\x00\x00\x00\x64TEST    \x00\x01\xe2\x08"
  in
  let data = Bigarray.Array1.create Bigarray.char Bigarray.c_layout (String.length frame) in
  String.iteri (fun i c -> data.{i} <- c) frame;
  let m = Itch.create data in
  assert (Itch.decode m ~off:0 = Message);
  assert (Itch.kind m = 'A' && Itch.locate m = 7 && Itch.timestamp m = 42);
  assert (Itch.side m = 'B' && Itch.next m = String.length frame)
```

## Reading a day

Give `Itch.create` a char bigarray in C layout, for example a file mapping.
Start at offset 0. While the offset is below the array length, call
`Itch.decode m ~off`. On `Message`, read the fields, then continue at
`Itch.next m`. Dispatch on `Itch.kind m`, the original type byte.
`Itch.locate m` indexes a table of instruments for that day. If names
are needed, copy the eight padded bytes with `String.init 8 (Itch.stock m)`
once per stock directory entry. Locate zero is for non-stock messages.

A reusable view makes filtering cheap. A reader can inspect the header
and skip other instruments without copying their payloads. There is no
callback or per-frame record. Only a successful decode moves the view.
Read fields before reusing the buffer or moving to the next frame.
The [interface](decoder.mli) lists the available accessors. Requesting a
field absent from the current message raises `Invalid_argument`.

The two-byte big-endian prefix counts bytes including the type and
excluding the prefix. The decoder proves the body fits, then matches
its length to the type before any field read. Failure results are
constant constructors:

- `Incomplete` for a missing prefix or body, including a partial final frame.
- `Unknown` for a complete frame with an unrecognised type.
- `Wrong_length` for zero length or a complete known frame of the wrong size.
- `Overflow` if an unsigned eight-byte field being decoded exceeds
  `max_int` (2⁶² − 1). In particular, neither reference on a replacement
  can wrap or alias another id.

Prices are integers in $0.0001, quantities in shares, timestamps in
nanoseconds since midnight Eastern. Layouts follow Nasdaq's
[TotalView-ITCH 5.0 specification](https://www.nasdaqtrader.com/content/technicalsupport/specifications/dataproducts/NQTVITCHSpecification.pdf),
data types and message formats on pages 4–20.

| Type | Fields available |
|---|---|
| A F E C X D U | Adds, executions, partial cancels, deletes and replacements |
| P Q B | Trades, crosses and broken trades |
| S R H I | System events, stock directory, trading action and NOII |
| Y L V W K J h N O | Checked size and common header only |

The decoder does no matching, feed recovery, code validation, transport
framing or decompression.

## Following a stock

[`Itch.Stock`](stock.mli) applies a stock's messages to its order book, a
[`Md.Orders`](../md/orders.mli), and can keep a
[`Hindsight`](../hindsight/README.md) record of them at the same time:

```ocaml
let h = Hindsight.create () in
let s = Itch.Stock.create ~tick:100 ~hindsight:h () in
(* for each message m of this stock, in file order *)
if Itch.Stock.apply s m then (* an event: note Itch.timestamp m *)
```

It knows three things about Nasdaq that a naive reading gets wrong, all found
by checking `Hindsight` against real orders:

- **Orders keep their place by entry, not by when they were shown.** An order
  can be held back and shown later. Order numbers are given out in entry order,
  so they say who is ahead. Rank by the time shown and up to 6% of a stock's
  trades seem to jump the queue. Rank by number and none of 233,297 did.
- **A trade away from the shown price (message C) says nothing about the queue
  at that price.** Outside the opening and closing auctions, 3,753 of 3,757
  were one tick worse for the resting order than it showed, the rest half a
  tick: orders displayed a tick back from where they can trade, to comply with
  a better quote on another exchange.
- **A halted stock's book can be crossed.** Orders rest without trading until
  the reopening is printed, so nothing placed then is marketable.

Those counts are AAPL, AMD, INTC, MSFT, SPY and TSLA on 30 December 2019 (the
6%, MSFT's, is up to 11:20; the rest is all day). Hidden trades (P) are left out of the record. They name no side, so
`Hindsight` can miss a fill inside the spread, never invent one.

## Tests and measurement

`scripts/build.sh @test/itch/runtest @examples/runtest` checks the example,
random round trips from a sequential encoder, every truncation, corrupt
lengths, wide fields and random bytes ending at the array boundary.
Run `scripts/fetch-data.sh itch-head` before testing to include the
30 December 2019 sample. The optional replay checks live ids, remaining
shares, spreads for trading stocks during system hours, and all final
levels against summed live orders. The sample ends before regular hours.

`Itch.Stock` is tested on 400 made-up days with late-shown orders, slid orders,
halts and reopenings, and on the real sample. Both compare `Hindsight` with
[a slow follower](../../test/itch/ghost.ml) that keeps no index and none of the
library's books. To repeat the whole-day check, download the day (3.5 GB)
and cut out some stocks:

```sh
scripts/fetch-data.sh itch-day
scripts/build.sh test/itch/slice.exe test/itch/real_hindsight.exe
gunzip -c data/itch/12302019.NASDAQ_ITCH50.gz |
  _build/default/test/itch/slice.exe data/itch/busy.itch TSLA AAPL MSFT SPY AMD INTC
_build/default/test/itch/real_hindsight.exe data/itch/busy.itch 6 20000
```

`JOBS=2 scripts/bench.sh itch_bench` on an Apple M4 Pro, over the sample's
2,299,781 messages and a book for every stock, including making and growing
the books:

| | ns/message | words/message |
|---|---:|---:|
| Decode, check and read the header | 15.82 | 0.0000 |
| and keep `Md.Orders` | 96.05 | 0.5976 |
| and follow with `Itch.Stock` instead | 114.27 | 3.0137 |
| and record `Hindsight` too | 194.44 | 8.5573 |

The words are buffer growth. File mapping and the table of stocks are outside
the timing. With no file, or with `--generated`, it makes adds, partial fills
and deletes up first.
