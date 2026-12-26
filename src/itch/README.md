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
The [interface](itch.mli) lists the available accessors. Requesting a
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
framing or decompression. See [replay](../../test/itch/replay.ml) for
applying displayed orders to [`Md.Orders`](../md/orders.mli). C removes
shares from the original resting price even when its execution price
differs. P, Q and B leave displayed depth alone.

## Tests and measurement

`scripts/build.sh @test/itch/runtest @examples/runtest` checks the example,
random round trips from a sequential encoder, every truncation, corrupt
lengths, wide fields and random bytes ending at the array boundary.
Run `scripts/fetch-data.sh itch-head` before testing to include the
30 December 2019 sample. The optional replay checks live ids, remaining
shares, spreads for trading stocks during system hours, and all final
levels against summed live orders. The sample ends before regular hours.

On an Apple M4 Pro, `JOBS=2 scripts/bench.sh itch_bench` over the
2,299,781 cached messages measured 16.15 ns and 0.0000 words per message
for framing, validation and a checksum of type, locate and timestamp.
Adding dispatch to one book per locate took 98.42 ns and 0.5976 words
per message in total, including book creation and growth. File mapping
and the top-level locate array are outside the timed interval. With no
file, or with `--generated`, the benchmark generates adds, partial fills
and deletes before timing.
