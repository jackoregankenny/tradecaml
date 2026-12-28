[← all libraries](../../README.md#libraries)

# `fix` · `tradecaml.fix`

One FIX session, so that both sides get every message, once and in order, however
often the connection drops. FIX 4.2, FIX 4.4, and FIXT 1.1 for FIX 5.0. It frames
and checks what arrives, numbers what you send, finds what went missing, keeps the
connection alive and carries on after a crash. You write the fields your broker
wants. From [the tests](../../test/fix/test_session.ml):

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

Then `Session.send s ~now "D" order` queues an order, and `f` gets each message
that is for you. TLS, the clock, the two files and the event loop are yours, so it
fits whichever you use.

## Reading and writing

A [message](message.mli) is read where it arrived, and only lent to `f`: the
compiler won't let you keep it. A field that is missing or can't be read raises, and
the session turns the message down for you, with the reason and the tag. So read what
you need first, then act on it.

Prices are whole numbers all the way. `Message.scaled m 44 ~places:2` reads
`101.25` as `10125`, and never rounds.

## Orders

[An example](../../examples/fix_orders.ml), to copy and adapt, sends what
[`working`](../working/README.md) decides, and tells it what comes back.
[Another](../../examples/fix_example.ml) goes through it step by step. It covers what is
easy to get wrong:

- Every change has a ClOrdID of its own, and names the last one that wasn't refused.
- A broker can refuse a second change before it answers the first.
- An order the other side missed isn't sent again. By then its price may be wrong, so
  it asks what became of it, and sends nothing until it knows.
- If a change never got there, the order it was to change is still working.
- An order can trade before the broker accepts it, and a status can count trades you have
  yet to hear of.
- The same fill can come twice. If one is cancelled, it stops for a person to look.

[A test](../../test/fix/test_orders.ml) runs it against an exchange that fills, refuses,
delays, repeats and disconnects at random. Nothing takes the position past its limit, and
both sides agree in the end.

## After a crash

Keep two things: the bytes you sent, and `expected`, the number of the next message
from the other side. The order in `step` matters. Deal with the messages, `save` your
answers, store `expected`, then `flush`. Stop anywhere in between and no
message is lost, but the last ones may come again, marked `Message.again`. So keep the
`ExecID` of each fill with your position, and count each once. An answer that wasn't
saved was never sent. So work out what to send from where you stand, as `working` does,
not from the message that comes in.

`Unix.write` writes everything or raises. If yours may stop short, go on until nothing
is `unsaved` before you store `expected`.

`restore` takes both, and returns how much of the file to keep, as the last write may
have been cut short. When both sides start again from 1, start both files again too.

That covers your program stopping. If the machine may lose power, `fsync` both files
before you `flush`. The first has your `Logon` in it, password and all, so look after
it.

## How it works

Incoming bytes are split at the separators, not by the length a message claims, so a
damaged one can't swallow the next. The length and checksum are checked once the end is
found. Only a data field is taken at its length. It may contain anything, even another
message, so after damage to one the session trusts nothing more on that connection. It
hangs up, and asks for the message on the next.

What you sent is one growing buffer, which is also the file. An array says where each
number starts. To send a message again is to copy its fields under a new header. All of
it stays in memory until both sides start again from 1, usually once a day.

[The rules](../../test/fix/rules.md) are listed case by case, under the numbers of FIX's
own test cases. Two things are left out: `NextExpectedMsgSeqNum` (789), and starting
again from 1 while logged on.

## How it's tested

There is a test for each rule, for all three versions, from both ends. They were written
from the rules, without looking at this code, against a plain second implementation.
Random runs then compare everything the two would send, damage messages, cut connections
mid-message, and restart from files that were cut short. The code above runs over real
sockets, crashes included.

`scripts/check-quickfix.sh` connects it to
[QuickFIX/Go](https://github.com/quickfixgo/quickfix), an engine it shares nothing with.
In 42 runs they trade a thousand orders and reports, lose the connection mid-message,
restart from a file, skip orders that shouldn't be sent again, start from 1, go quiet, and
send each other wrong names and numbers. Both sides check every message.

## Measurements

`scripts/bench.sh bench_fix` on an Apple M4 Pro on mains power. The
[benchmark](../../bench/bench_fix.ml) sends and receives a million of each.

| Operation | Time | Minor words |
|---|---:|---:|
| Receive a 220-byte `ExecutionReport`, check it and read six fields | 0.75 µs | 0 |
| Write a `NewOrderSingle` of seven fields | 0.36 µs | 0 |
