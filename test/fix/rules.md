# What the session does

One line for each case in FIX's own session test cases
([FIXT 1.1](https://www.onixs.biz/fix-dictionary/fixt1.1/section_test_cases.html)),
under its numbers there, then what those leave open. *Expected* is the next
number we want from the other side. *Counts* means expected goes up by one.
*Hang up* means: send a `Logout` (5) with the reason as `Text` (58), then `Over`
at once, without waiting for theirs.

## Logging on

| Case | What happens | What we do |
|---|---|---|
| 1B a, b | `connected` | Queue a `Logon` (A) with `EncryptMethod` 98=0, `HeartBtInt` 108, 141=Y if resetting, 1137 on FIXT, then the caller's fields. |
| 1B c | They answer with a `Logon` | `Ready`. If its number is above expected, ask for what is missing. |
| 1B d, 1S d | Their `Logon` is wrong in some way below | As that way says, then `Over` without going through `Ready`. Doesn't count. |
| | It has no 98 or 108, or no 1137 on FIXT | The same: `Reject`, reason 1. Reason 5 if 98 isn't 0, 108 isn't above 0, or 1137 isn't ours. |
| 1B e | Something else comes first | Hang up. A `Logout` instead is a refusal: `Over`, and `reason` is its text. It doesn't count, as they may not count it either: a number too high can be put right, and one too low can't. |
| 1S a | `accepted`, and a `Logon` comes | Answer with ours, using their 108, then as 1B c. |
| 1S b, c | `accepted`, and the names are wrong | `Over`, and send nothing. |
| 1S e | `accepted`, and something else comes first | `Over`, and send nothing. |
| | Only one side has 141=Y | Hang up, and don't count it. Except: we asked to reset, and their answer is numbered 1. |
| | Both do | Both sides are at 1, so our `Logon` is 1 and expected is 2 after theirs. What was sent before is forgotten, and `save` starts again with this `Logon`. |
| | A `Logon` while `Ready` | Counts. `Reject` (3) it with reason 11, unless it is marked 43=Y. |

## Every message

| Case | What happens | What we do |
|---|---|---|
| 2 a | Its number is expected | Counts. |
| 2 b | Above expected | Drop it, and send a `ResendRequest` (2) from expected to 0, meaning no end. Don't ask again while that is being answered: until expected passes the highest number seen when we asked, or a heartbeat interval goes by with expected unchanged. |
| 2 c | Below expected, without 43=Y | Hang up: `MsgSeqNum too low, expecting 7 but received 5`. |
| 2 d, m, t; 3 b, c, e | Damaged: see below | Skip it. Doesn't count. |
| 2 e | Below expected, with 43=Y | Ignore it. We have had it. |
| 2 f | 43=Y and 122 after 52 | `Reject`, reason 10, and hang up. Doesn't count: see below. |
| 2 g | 43=Y without 122 | `Reject`, reason 1, tag 122. Counts. But a `SequenceReset` (4) is taken as it is: some leave 122 out of those, where it says nothing. |
| 2 i | Wrong `BeginString` (8) | Hang up. |
| 2 k | Wrong 49 or 56 | `Reject`, reason 9, and hang up. Doesn't count: see below. |
| 2 o | `SendingTime` (52) more than 120 s from now | `Reject`, reason 10, and hang up. Doesn't count: see below. |
| | 34 or 52 missing or unreadable | 34: hang up. 52: `Reject`, reason 1 or 6, tag 52, and it counts. |
| 14 d | A tag with no value | `Reject`, reason 4. Counts. |
| | A tag that isn't a number from 1 up, or a field without `=` | `Reject`, reason 0. Counts. |
| | Data that isn't as long as the field before it says | `Reject`, reason 6, with its tag. Counts. |
| | A kind (35) longer than 32 bytes | `Reject`, reason 11, tag 35. Counts. |

In 2 f, k and o FIX counts the message. We don't, because the caller never saw it: if
our clock was wrong, that would lose a fill for good. This way the next connection
starts by asking for it. If nothing has been put right by then the same happens again,
until someone does or both sides start from 1.

Which fields a kind of message may or must have is up to the exchange, and so up
to you: 2 q, 2 r and the rest of 14 are what `Message.Invalid` is for. Header fields
may come in any order after the first three (15).

**Damaged** means it can't be told apart from noise: 8, 9 and 35 aren't the first
three fields, 9 isn't the count of bytes from after its own separator up to and
including the one before `10=`, 10 isn't last with three digits or isn't the sum of
every byte before it modulo 256, or it is longer than a million bytes. Look for the
next message from the next `8=FIX` that begins a field or the first byte after what
was skipped. A bad 9 must not swallow a good message after it, nor make us wait
for bytes that will never come once one has arrived whole.

The value of a data field may contain separators, and even something that looks like
a whole message. It comes straight after its length, such as 95 and 96. Take the
length at its word only if the value then ends inside the message, going by 9: if it
doesn't, one of the two is wrong. The pairs are the 83 of FIX 5.0 SP2, which include
those of every version before it.

So if a damaged message has any such tag in it, what looks like the next message might
be data inside this one, a fill that never happened. Nothing after it can be trusted.
Hang up, or if we are waiting for the first `Logon` just `Over`, and drop the rest. It
doesn't count, so it is asked for on the next connection. If a message stops short
inside data, those after it are taken for the rest. Then the checksum is wrong, or
too little comes and case 6 ends the connection.

A `Reject` has 45, 372, 371 if there is a tag to blame, and 373, except that FIX 4.2 has
no reasons above 11, so there a higher one from the caller is left out.

## Keeping it alive

| Case | What happens | What we do |
|---|---|---|
| 4 a | We have sent nothing for the heartbeat interval | `Heartbeat` (0). |
| 4 b | A `TestRequest` (1) | `Heartbeat` with its 112. `Reject`, reason 5, if that is longer than half a million bytes. |
| 5, 7 | A `Heartbeat`, a `Reject` | Counts. A `Reject` goes to the caller. If the caller can't read it, that is all: answered with another, it might go on for ever. |
| 6 | No whole message has come for the interval and a fifth | `TestRequest`. |
| | Then none for as long again | Hang up. Any whole message will do, not only a `Heartbeat` with our 112: it shows that they are there, and if they can't hear us they will hang up themselves. |
| | The clock is put back | Everything due stays as far off as it was. If a message is then sent again from before that, now is its 122 as well as its 52: 122 mustn't be later. |

## Sending again

| Case | What happens | What we do |
|---|---|---|
| 8 | A `ResendRequest` | Go through what we sent from 7 to 16 in order, or to the last if 16 is 0 or beyond it. Each of the caller's messages, and each `Reject`, that `resend` keeps goes again with its own number, 43=Y, a new 52, and its first 52 as 122. Each run of others becomes one `SequenceReset` (4) with 123=Y, 43=Y, the first one's number as 34 and the one after the last as 36. A `Reject` is always kept, without asking. |
| | From 0, or from beyond what we have sent | `Reject`, reason 5, tag 7. Counts. |
| 20 | Its own number is above expected | Answer it first, then ask for what we are missing. Answer it only this once: if it comes again, it is marked 43=Y. |
| 10 a | 123=Y, its number above expected | As 2 b. |
| 10 b | At expected, and 36 above it | Expected becomes 36. |
| 10 c, d | Below expected | As 2 e and 2 c. |
| 10 e | At expected, and 36 not above it | `Reject`, reason 5, tag 36. Counts. |
| 11 a, b | 123 absent or N, 36 at or above expected | Expected becomes 36, whatever its number. |
| 11 c | 36 below expected | `Reject`, reason 5, tag 36. Doesn't count. |
| | 123 is something else | It isn't a reset, so its number counts as any other's: 2 b above expected. At expected, `Reject`, reason 6, tag 123. Counts. |
| | Their session message marked 43=Y, at expected | Counts. Nothing else, except a `Reject`, which goes to the caller, and 10 and 11. |

## Logging off

| Case | What happens | What we do |
|---|---|---|
| 12 | `logout` | Send a `Logout`. `Over` when theirs comes, or after ten seconds. |
| | `logout` before their `Logon` has come | `Over`. Send a `Logout` first if we opened the connection. |
| 13 a | Theirs, answering ours | Counts. `Over`. |
| 13 b | Theirs, unasked | Answer with ours. `Over`, and `reason` is its text. |
| | Theirs, numbered above expected | `Logging_out`, and ask for what is missing: it may be the last fill of the day, and there may be no next time. Once expected has passed it, as 13 a or b. If that takes more than ten seconds, the same, with `Logout timeout` as the reason. |

16 is up to you: `send` raises unless `Ready`, so nothing goes out late. 17 is for
encryption, which a TLS connection does better. 18 and 19 are fields to read
yourself: 115 and 128, and `Message.again`. `NextExpectedMsgSeqNum` (789) and starting
again from 1 while logged on aren't supported.
