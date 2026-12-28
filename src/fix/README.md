[← everything in tradecaml](../../README.md#libraries)

# `fix`: talk to a broker and catch up after a disconnect

FIX is a way to send orders and get reports from a broker. This library checks and
numbers messages, keeps one connection alive and asks for missing messages in order.
You supply the broker’s fields, the secure connection (TLS), a clock, two files and
the loop that waits for work.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.fix` to
`libraries` in your `dune` file. It only runs outside the browser.

From [the socket tests](../../test/fix/test_session.ml), an order to buy 100 shares of
AAPL at up to 101.25 and one step of the loop. Call `step` when there’s data to read
and by `Session.tick_at`. `now` counts nanoseconds since 1970.

```ocaml
open Fix

let order (w @ local) =
  Writer.string w 11 "42"; Writer.string w 55 "AAPL"; Writer.char w 54 '1';
  Writer.int w 38 100; Writer.char w 40 '2'; Writer.scaled w 44 10125 ~places:2

(* A number, in a file of its own. *)
let store file n =
  ignore (Unix.lseek file 0 SEEK_SET : int);
  ignore (Unix.write_substring file (Printf.sprintf "%19d" n) 0 19 : int)

(* Call this when there is something to read, and by [Session.tick_at]. *)
let step s socket ~sent ~expected ~readable ~now f =
  if readable then Session.receive s ~now (Unix.read socket) f;
  Session.tick s ~now;
  Session.save s (Unix.write sent);
  store expected (Session.expected s);
  Session.flush s (Unix.write socket);
  if Session.state s = Over then (Unix.close socket; Session.disconnected s)
```

`Session.send s ~now "D" order` queues the order. `f` gets each message meant for you.

| Name | What it does |
|---|---|
| [`Session`](session.mli) | Logs on, sends and receives messages, tracks missing numbers and restores a saved session |
| [`Message`](message.mli) | Reads fields by tag, the number FIX gives each field |
| [`Writer`](writer.mli) | Writes the fields your broker expects |

## Read the fields before acting

The message borrows the bytes that arrived. The compiler won’t let you keep it after
`f` returns. Reading a missing or invalid field raises `Message.Invalid`. If you let that
leave `f`, the session rejects the message with the reason and tag, unless the message is
itself a rejection. Any other exception comes back to you.

Keep prices as whole numbers. `Message.scaled m 44 ~places:2` reads `101.25` as `10125`
and never rounds.

## Follow an order through changes

[Copy this example](../../examples/fix_orders.ml) to send orders from
[`working`](../working/README.md) and pass replies back. [See each step](../../examples/fix_example.ml).
These are the rules the example follows.

- Give every change its own client order id (`ClOrdID`). Refer to the last one the
  broker didn’t refuse. A broker can refuse a second change before answering the first.
- Your `resend` function decides what to send again. The example skips missed orders
  because the price may now be wrong. It asks what happened and sends nothing until
  it knows. If a change never arrived, the previous order is still active.
- A fill (a trade on your order) can arrive before acceptance. A status report can
  include fills you haven’t heard about. The same fill can arrive twice. If a fill is
  cancelled, the example stops for a person to check.

## Recover after a crash

**Keep this order or you can lose messages or replies.**

1. Receive the messages and store what they changed.
2. `save` the outgoing bytes to the first file. The example uses `Unix.write`, which
   writes everything or raises. For a writer that can stop short, repeat until `unsaved`
   is zero.
3. Store `expected`, the next incoming message number, in the second file.
4. If the machine could lose power, `fsync` both files. Then `flush` to the connection.

**Protect the first file. It contains the `Logon` password.** Keep both files together.
On restart, call `restore` with both before doing anything else. Cut the first file to
the length it returns in case the last write stopped halfway. When both sides restart
at 1, start a new pair of files too. Keep the old pair until `Ready`.

`Message.again` means the sender may have sent this before, perhaps under another number.
It can’t tell you if you already acted.
Store each fill’s `ExecID` with your position (how much you hold) and count it once.
An unsaved reply never went out. Decide what to send from your saved position and orders.

## Limits

It supports FIX 4.2, FIX 4.4 and FIXT 1.1 for FIX 5.0. It leaves out
`NextExpectedMsgSeqNum` (789) and restarting at 1 while logged on.
**It hasn’t been used with a real broker.**

Everything you send stays in memory until both sides restart at 1, usually daily.
To send again it finds the saved fields by number and gives them a fresh header.

The reader finds separators before checking message length and checksum, a number that
helps detect damage. A bad length can’t swallow the next message. One exception is a
data field, which can contain anything, even a whole message. The reader has to trust
its length. If that message is damaged it disconnects and asks again on the next connection.

## How it's tested

[Each rule](../../test/fix/rules.md) has tests for all three versions at both ends.
A second version written independently from the rules provides the expected replies.
Random runs compare every outgoing message, damage messages, disconnect halfway through
and restart from short files. The example above runs over real sockets, crashes included.

[The order test](../../test/fix/test_orders.ml) trades with a simulated exchange that
randomly fills, refuses, delays, repeats and disconnects. Both sides must agree at the
end and the position must stay within its limit throughout.

`scripts/check-quickfix.sh` connects to [QuickFIX/Go](https://github.com/quickfixgo/quickfix).
In 42 runs they exchange a thousand orders and reports, disconnect mid-message, restart
from a file, skip outdated orders, start from 1, go quiet and send wrong names and
numbers. Both sides check every message.

## Speed

Run `scripts/bench.sh bench_fix`. On an Apple M4 Pro on mains power, the
[test](../../bench/bench_fix.ml) sent and received a million of each. Times are
microseconds per message. The last column counts new memory for small objects.

| Operation | Time | Minor words |
|---|---:|---:|
| Receive a 220-byte `ExecutionReport`, check it and read six fields | 0.75 µs | 0 |
| Write a `NewOrderSingle` of seven fields | 0.36 µs | 0 |
