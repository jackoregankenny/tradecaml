[← everything in tradecaml](../../README.md#libraries)

# `itch`: read a day of Nasdaq orders

Read Nasdaq’s daily TotalView-ITCH 5.0 files. Follow every visible order for one stock
or keep a book of waiting orders for each stock. You can also record the day to try
orders of your own afterwards.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.itch` to
`libraries` in your `dune` file. It needs a native program, which is what `dune` builds
by default. It doesn’t work in a browser or in bytecode.
You need a 64-bit machine.

[This example](../../examples/itch_example.ml) reads one order to buy 100 shares at $12.34.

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

| Name | What it does |
|---|---|
| [`Itch`](decoder.mli) | Reads one message from the file and gives you its fields and the next position |
| [`Itch.Stock`](stock.mli) | Follows orders in one stock and optionally records them for [`Hindsight`](../hindsight/README.md) |

## Read a day

1. Give `Itch.create` a C-layout `char` bigarray, for example a file mapped into memory.
   Decompress it yourself first. Start at byte 0.
2. While the position is below the array length, call `Itch.decode m ~off`. On `Message`,
   check the type (`Itch.kind m`) and the stock’s number for that day (`Itch.locate m`).
   Zero means the message isn’t about one stock.
3. Read the fields you need, then move to `Itch.next m`. To keep names, copy the eight
   space-padded characters with `String.init 8 (Itch.stock m)` once per directory entry.

**Read before moving on or reusing the bytes.** Only a successful read moves the view.
It reuses the same memory, so you can skip other stocks without copying anything.
Asking for a field that isn’t there raises `Invalid_argument`.

Prices count units of $0.0001, amounts count shares and times count nanoseconds since
midnight US Eastern time. See pages 4–20 of the
[Nasdaq specification](https://www.nasdaqtrader.com/content/technicalsupport/specifications/dataproducts/NQTVITCHSpecification.pdf).

| Type | What you can read |
|---|---|
| A F E C X D U | New orders, trades against orders, partial cancellations, deletions and replacements |
| P Q B | Trades, crosses (orders matched together at one price) and trades later cancelled |
| S R H h I | System events, stock names, trading status, pauses and the imbalance between buys and sells before an auction (NOII) |
| Y L V W K J N O | Size check and common header only |

## When a message won’t read

The first two bytes give the length, highest byte first. It includes the type but
excludes those two bytes. The decoder checks the whole message fits and the length
matches the type before reading any fields.

| Result | Reason |
|---|---|
| `Incomplete` | Missing length or body, including a partial last message |
| `Unknown` | Complete message with an unknown type |
| `Wrong_length` | Zero length or a complete known type with the wrong size |
| `Overflow` | An unsigned eight-byte field being read exceeds `max_int` (2⁶² − 1). Neither id in a replacement can wrap into another id |

The decoder doesn’t match orders, recover missing messages, validate codes or unpack
messages from a network connection.

## Following a stock

Pick out one stock’s messages yourself, in file order. `Itch.Stock` updates its
[`Md.Orders` book](../md/orders.mli). Give it an empty `Hindsight` record to keep the
history too. Here’s the outline of the loop in [the example](../../examples/itch_example.ml).

```ocaml
let h = Hindsight.create () in
let s = Itch.Stock.create ~tick:100 ~hindsight:h () in
(* for each message m of this stock, in file order *)
if Itch.Stock.apply s m then (* an event: note Itch.timestamp m *)
```

`apply` returns true for an event to record. The book keeps the original prices.
`~tick:100` records history in cents. A tick is the smallest price step you choose.
Between ticks, buy prices round down and sell prices up. Every visible size change
counts, even while trading is paused. A trade at another price still removes shares
where they were shown. When trading resumes, one big order can meet several prices,
so the recorder reports the whole remaining book once.

## What affects your place in the queue

These checks used AAPL, AMD, INTC, MSFT, SPY and TSLA on 30 December 2019.

**An order can appear late.** Its number tells you when it joined the queue relative
to other orders. It can be ahead of one you saw first. Of 229,461 trades at the displayed price, none jumped past
a lower order number at that price.

**An order can trade at a different price.** A type C trade away from the displayed price
doesn’t tell you the queue there traded. There were 3,836 such trades. Excluding those
at an auction’s exact time, 3,791 of 3,795 were one cent worse for the waiting order
and four were half a cent worse. This fits orders displayed one cent back to respect a
better price on another exchange. The file gives no reason.

**Buy prices can exceed sell prices during a halt.** Orders wait without trading.
An auction matches orders at one price to reopen the stock. Some trades arrive before
the announcement of that price, others about a millisecond after it and the trading
status update, mixed with new orders. Until then the book can show shares already sold.

After the auction, the recorder waits until trading is allowed, the best buy price is below
the best sell price and no orders are left that should have traded in the auction. It starts
again at the first ordinary order message that finds all three true. Late reports can’t fill
an order placed after the auction price was announced.

## What the file can’t tell you

- **An unseen order may be ahead.** If its number exceeds every one seen for that
  stock so far, it looks as though it joined later. `Hindsight` may say you traded too
  early. Assuming other stocks share the same numbering, `unseen.exe` estimates 0.15%
  of SPY orders and 0.26% of TSLA orders. Most stocks use another sequence, so it can’t
  estimate theirs.
- **At the auction price some orders trade and some don’t.** Until a late report
  arrives an order can look available after trading resumes. This affected none of
  the reopenings checked below.
- **The restart time is approximate.** A waiting order misses anything the first
  ordinary message removes. A better-priced order left over from the auction delays
  the restart until it goes. Part of an MBOT order delayed it by three messages.
- **Hidden trades (`P`) don’t say which side was waiting.** `Itch.Stock` ignores them because it
  can’t tell which displayed orders would have traded. It can miss a trade between the
  best buy and sell prices.
- **Reused ids can slip through.** Nasdaq promises a fresh number for each order that
  day. `Itch.Stock` refuses a number that was once the highest shown, and one that a waiting
  order still has. Other reuse can go unnoticed.

## Tests and measurement

Run `scripts/build.sh @test/itch/runtest @examples/runtest`. It checks the example,
random messages written by a separate encoder, every cut-short version, bad lengths,
large numbers and random bytes ending exactly at the array boundary.

Run `scripts/fetch-data.sh itch-head` first to include the 30 December 2019 sample.
It ends before regular hours. The replay checks ids, remaining shares, gaps between
the best prices for stocks trading during system hours, and all final price totals.

On that sample and 400 made-up days with delayed displays, price changes, halts and
reopenings, [a slower reader](../../test/itch/ghost.ml) follows even partial trades.
It checks past amounts and price order without using the library’s books or index.

It shares the same rules, so [another test](../../test/itch/auction.ml) uses the whole
day to check what really happened. An order placed during a halt at a better price must
trade by the auction announcement. A worse one mustn’t. Until the last late report,
every further match needs an ordinary trade or an opposite order left by the auction.
Afterwards an order must trade immediately exactly when an opposite order would match it.
All 24 reopenings in 12 stocks that day passed.

To repeat the full check, download the day (3.5 GB) and pick out the stocks.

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

## Speed

`JOBS=2 scripts/bench.sh itch_bench` on an Apple M4 Pro, average of two runs over
2,299,781 messages. It includes making and growing a book for every stock, excluding
mapping the file and the stock table. Times are nanoseconds per message.

| | ns/message | words/message |
|---|---:|---:|
| Decode, check and read the header | 10.60 | 0.0000 |
| and keep `Md.Orders` | 61.71 | 0.5976 |
| and follow with `Itch.Stock` instead | 73.09 | 3.0369 |
| and record `Hindsight` too | 218.99 | 19.9238 |

Of those messages 2,066,551 were stock events. Compared with `Stock` alone, recording
took about 162 ns per event and used 150.34 bytes, with 99.85 still in use after memory
cleanup. That includes creating records and growing buffers. Without a file or with
`--generated`, the test first makes up new orders, partial trades and deletions.
