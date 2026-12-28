[← all libraries](../../README.md#libraries)

# `fix` · `tradecaml.fix`

One FIX 4.2, FIX 4.4 or FIXT 1.1 session. It numbers messages, checks
what comes in and recovers gaps across connections. You write the fields
the exchange wants. From the [tests](../../test/fix/test_session.ml):

```ocaml
open Fix
open Session

let order (w @ local) =
  Writer.string w 11 "42"; Writer.string w 55 "AAPL"; Writer.char w 54 '1';
  Writer.int w 38 100; Writer.char w 40 '2'; Writer.scaled w 44 10125 ~places:2

let trade s ~now =
  if state s = Ready then ignore (send s ~now "D" order : int)
```

## Connecting

Use one domain. Supply the socket, TLS, credentials and clock. Times
are UTC nanoseconds since 1970. Call `connected` when you open the
connection or `accepted` when they do. Call `flush` with `Unix.write fd`
when writable, `receive` with `Unix.read fd` and your handler when readable,
and `tick` at `tick_at`. Each call does at most one read or write. On
`Over`, finish flushing, close and call `disconnected`. Reuse the session
when you reconnect.

Read what you need from a [message](message.mli) before acting. Neither
the message nor the [writer](writer.mli) can outlive its callback.
A missing or unreadable field raises `Message.Invalid`. Let it escape
to send a Reject. You decide which orders are still worth resending
and how to reconcile orders the exchange might already have.

## Recovery

Before each `flush`, use `save` to write the outgoing bytes durably.
Keep `expected` with your application state after handling a message.
After a crash, give both to `restore`. A partial last message is dropped.
Use the offset given to the next `save` as the file offset too, truncating
any stale tail there. Start a new file when resetting both sides to 1.
Protect the file like the connection itself. It includes the Logon.

## How it works

The parser records the ends of each field as it arrives, skipping binary
data by its own length. It checks BodyLength and CheckSum at the trailer.
One growing buffer holds every transmission, including replays. An array
maps each sequence number to its first transmission. On recovery only
originals advance the counter. See the [interface](session.mli) and
[session rules](../../test/fix/rules.md).
