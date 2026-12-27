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
| S R H h I | System events, stock directory, trading action, operational halt and NOII |
| Y L V W K J N O | Checked size and common header only |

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

The record keeps every displayed size change, even during halts. A trade
at a different price still removes shares where they were shown. On a
coarser grid, bids round down and offers round up. When matching resumes,
a large waiting order can meet several levels, so the recorder reports
the whole remaining book once.

It knows three things about Nasdaq that a naive reading gets wrong, all found
by checking `Hindsight` against real orders:

- **Orders keep their place by entry, not by when they were shown.** An order
  can be held back and shown later. Order numbers are given out in entry order,
  so they say who is ahead. Of 229,461 trades at the price their order showed,
  none passed an order at that price with a lower number.
- **A trade away from the shown price (message C) is not a trade in the queue
  at that price.** There were 3,836 of these. Leaving out those stamped with
  an auction's own time, 3,791 of 3,795 were one tick worse for the resting
  order than it showed and the other four half a tick. That fits orders
  displayed a tick back from where they can trade, to comply with a better
  quote on another exchange, though the feed gives no reason.
- **A halted stock's book can be crossed.** Orders rest without trading, and
  nothing placed then is marketable. A reopening comes as some of the auction's
  executions, its print, the trading action, and then the other executions, a
  millisecond or so later with new orders among them. Until they are in, the
  book shows orders already sold. Those priced through the print should all go,
  so trading resumes with the first ordinary message to find none of them left.
  Late reports fill nothing placed after the print.

Those counts are AAPL, AMD, INTC, MSFT, SPY and TSLA through 30 December 2019.

What it cannot know:

- **Orders entered but not yet shown.** One entered before a hypothetical order
  and shown after it should be ahead. If its number is above every one shown
  for the stock so far, nothing gives it away and it is placed behind, so
  `Hindsight` can report a fill too early. `unseen.exe` estimates how many from
  other stocks' numbers, taking those to be in entry order too: 0.15% of SPY's
  orders and 0.26% of TSLA's. It cannot say for most stocks, whose numbers come
  from a different sequence.
- **Orders at exactly the auction's price.** Some trade in it and some don't.
  If trading resumes before one is reported taken, it looks available. That
  happened to no order in the reopenings checked below.
- **When trading is back.** An order waiting through a halt meets the book at
  the first ordinary message, not at the trading action, and misses what that
  message removes. An order priced through the print that the auction left over
  holds trading up until it goes. Part of an MBOT order did, for three messages.
- **Hidden trades (P)** name no side, so they are left out. A fill inside the
  spread can be missed.
- **Reused numbers.** Nasdaq promises a new number for every order each day.
  Reuse is refused when the number was once the highest shown, and otherwise
  goes unnoticed.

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
library's books. It follows partial fills and checks past sizes and
the order of levels against the orders it saw. It does share the rules
above, so reopenings are also checked
[against the outcome](../../test/itch/auction.ml), knowing the whole day.
Wherever in the halt it was placed, an order better than the printed price must
fill by the print and a worse one must not. From then to the last late report,
no order may fill without an ordinary trade, or an opposite order the auction
did not take, to account for it. After that an order must be marketable exactly
when one opposite would meet it. All 24 reopenings on 30 December 2019, in 12
stocks, pass.

To repeat the whole-day checks, download the day (3.5 GB) and cut out some
stocks:

```sh
scripts/fetch-data.sh itch-day
scripts/build.sh test/itch/slice.exe test/itch/unseen.exe test/itch/real_hindsight.exe
day=data/itch/12302019.NASDAQ_ITCH50.gz bin=_build/default/test/itch
gunzip -c $day | $bin/slice.exe data/itch/busy.itch TSLA AAPL MSFT SPY AMD INTC
gunzip -c $day | $bin/slice.exe data/itch/halts.itch \
  ARDS CETXP FVEVV MBOT MKD QUIK SLGL WKEY WRLS YI ZJZZT ZWZZT
TRADECAML_DATA="$PWD/data" JOBS=2 scripts/build.sh @test/itch/whole_day
gunzip -c $day | $bin/unseen.exe SPY TSLA
```

`JOBS=2 scripts/bench.sh itch_bench` on an Apple M4 Pro, over the sample's
2,299,781 messages and a book for every stock, including making and growing
the books. Times are the mean of two runs.

| | ns/message | words/message |
|---|---:|---:|
| Decode, check and read the header | 10.60 | 0.0000 |
| and keep `Md.Orders` | 61.71 | 0.5976 |
| and follow with `Itch.Stock` instead | 73.09 | 3.0369 |
| and record `Hindsight` too | 218.99 | 19.9238 |

Of those messages, 2,066,551 were stock events. Subtracting the run
with just `Stock`, recording cost about 162 ns per event, allocated
150.34 bytes and kept 99.85 bytes live after collection. This includes
creating the records and growing their buffers. File mapping and the
table of stocks are outside the timing. With no file, or with
`--generated`, the benchmark makes adds, partial fills and deletes up
first.
