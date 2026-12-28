@@ portable

(** One FIX session, so that both sides get every message, once and in order,
    however often the connection drops.

    It splits the bytes that arrive into messages and checks them, numbers what
    you send, notices what went missing and asks for it, sends again what the
    other side missed, keeps the connection alive, and logs on and off. What is
    left is yours: orders, fills and quotes.

    It opens no connection, reads no clock and writes no file. {!receive} and
    {!flush} take functions shaped like [Unix.read] and [Unix.write]:

    {[
      let s = Session.create Fix44 ~sender:"DESK" ~target:"EXCH" ~resend:(fun _ -> false) in
      Session.connected s ~now:(now ());
      Session.flush s (Unix.write socket);
      (* … when the socket has something to read: *)
      Session.receive s ~now:(now ()) (Unix.read socket) on_report;
      if Session.state s = Ready then
        ignore (Session.send s ~now:(now ()) "D" (fun w ->
          Writer.string w 11 "1"; Writer.string w 55 "AAPL"; Writer.char w 54 '1';
          Writer.int w 38 100; Writer.char w 40 '2'; Writer.scaled w 44 10125 ~places:2) : int);
      Session.flush s (Unix.write socket)
    ]}

    Times are nanoseconds since 1970, UTC, and one before that counts as 1970. If
    the clock is put back, whatever was due stays as far off as it was. Use a session
    on one domain. Apart from what your functions do, a session allocates only to
    grow. It keeps everything it has sent, in case it is asked for again.

    The functions you give it run while it is halfway through something. Only the
    one that {!receive} gives messages to may change the session. From any other,
    that raises [Invalid_argument].

    {{:https://github.com/jackoregankenny/tradecaml/blob/main/test/fix/rules.md}The
    rules it follows} are listed one by one, with the tests of each. *)

type t

type version =
  | Fix42
  | Fix44
  | Fixt of string
      (** FIXT 1.1, with the version its messages are in ([DefaultApplVerID]):
          ["9"] for FIX 5.0 SP2. *)

val create :
  ?heartbeat:int -> ?header:string -> ?logon:(Writer.t @ local -> unit)
  -> version -> sender:string -> target:string
  -> resend:(Message.t @ local -> bool) -> t
(** A session that has yet to send or receive anything. [sender] is you.

    [heartbeat] is how many seconds either side may stay silent, 30 unless you
    say. A side that was {!accepted} uses the other's. [header] is any other
    fields to put in the header of every message, such as ["50=TRADER1\x01"], and
    [logon] adds your own to the [Logon], such as a password.

    [resend] decides, when the other side has missed something you sent, whether
    to send it again. It gets each such message in turn, as it was. An order that
    was right a minute ago seldom is now, so say no to those, then ask what became
    of them: the other side may have had them after all. Raising {!Message.Invalid},
    because a field you wanted to look at isn't there, is also a no. Any other
    exception from [resend] or [logon] comes out of {!receive} and leaves the state
    {!Over}, as what was being sent is incomplete. They can ask for it again on the
    next connection. Out of {!connected}, it leaves the state {!Off}.
    @raise Invalid_argument if [heartbeat < 1], or if a name is empty or has the
    separator in it, or [header] isn't whole fields that {!Writer} would take. *)

(** {1 The connection} *)

type state =
  | Off  (** No connection. *)
  | Logging_on  (** Waiting for the other side's [Logon]. *)
  | Ready  (** You can {!send}. *)
  | Logging_out
      (** Waiting for the other side's [Logout], or for what came before it. *)
  | Over  (** {!flush}, close the connection, then say {!disconnected}. *)

val state : t -> state [@@zero_alloc]

val connected : ?reset:bool -> t -> now:int -> unit
(** You opened the connection. Queues a [Logon]. With [~reset:true] it asks for
    both sides to start again from 1, and forgets what either sent before. If the
    other side doesn't, or does when you didn't ask, the state becomes {!Over}. So
    agree with it first when that is to happen.
    @raise Invalid_argument unless {!Off}. *)

val accepted : ?reset:bool -> t -> now:int -> unit
(** They opened it. Waits for their [Logon], then answers it. Everything else is
    the same from either end, so a test can join two sessions together.
    @raise Invalid_argument unless {!Off}. *)

val logout : t -> now:int -> string -> unit
(** Ask to finish, with a reason if it isn't [""]. Messages can still arrive
    until the state is {!Over}, which takes ten seconds at most, or no time if you
    were still {!Logging_on}. Does nothing if {!Off}, {!Logging_out} or {!Over}.
    @raise Invalid_argument if the reason has the separator in it. *)

val disconnected : t -> unit
(** The connection has gone. What you sent may not have arrived, or not even been
    flushed. Once logged on again, the other side asks for what it missed. Does
    nothing if {!Off}.
    @raise Invalid_argument from inside {!receive}, which has a message out on loan. *)

val reason : t -> string
(** Why the state last became {!Over}: what the other side's [Logout] said, or
    what went wrong. [""] if nothing did. *)

(** {1 Bytes} *)

val receive :
  t -> now:int -> (Bytes.t -> int -> int -> int) @ local -> (Message.t @ local -> unit) @ local -> unit
(** [receive t ~now read f] calls [read buffer offset length] once for what has
    arrived, then [f] with each message that is for you, in order and without
    gaps. That is all but the session's own kinds, 0 to 5 and A, apart from
    [Reject] (3): something you sent was turned down, and [RefSeqNum] (45) is the
    number {!send} gave it, or that of a message of the session's own. If [read]
    returns 0 the connection has gone, as {!disconnected}. If it raises, nothing has
    changed.

    [f] may {!send}. If it raises {!Message.Invalid}, the message is turned down
    with a [Reject], unless it is one itself. Any other exception comes out of here.
    Either way the message has been received and won't come again. After an exception,
    call this once more for the messages that had already arrived behind that one.
    That call doesn't [read].

    A message damaged on the way, or longer than a million bytes, is skipped, then
    asked for again. If something can't be put right on this connection, the session
    sends a [Logout] that says so and is {!Over}. That goes for a number lower than
    expected, a wrong name, a clock more than two minutes out, or damage to a message
    with a data field in it, as there is no telling where that ends. After the last
    three, the message at fault comes again on the next connection, and is refused
    again if nothing has been put right.
    @raise Invalid_argument if {!Off}, or from inside [f]. *)

val flush : t -> (Bytes.t -> int -> int -> int) @ local -> unit
(** Calls [write buffer offset length] with what there is to send, once, unless
    there is nothing. It returns how many bytes it took. The rest wait. Once you
    have used {!save} or {!restore}, this offers only what has been saved. *)

val unsent : t -> int [@@zero_alloc]
(** Bytes waiting for {!flush}. *)

(** {1 Time} *)

val tick : t -> now:int -> unit
(** Do whatever is due: send a heartbeat, ask whether the other side is there, or
    give up on it. *)

val tick_at : t -> int [@@zero_alloc]
(** When to call {!tick} next if nothing else happens. [max_int] if {!Off} or
    {!Over}. *)

(** {1 Sending} *)

val send : t -> now:int -> string -> (Writer.t @ local -> unit) @ local -> int
(** [send t ~now kind f] queues a message of this kind with the fields [f] writes,
    and returns its number ([MsgSeqNum]). If [f] raises, nothing is sent and no
    number is used.
    @raise Invalid_argument unless {!Ready}, if the session sends this kind itself
    (0 to 5 and A), if [kind] is longer than 32 bytes, or if the message comes to
    more than a million, counting 31 for what it takes to send it again. *)

(** {1 Starting again after a crash}

    Numbers must carry on from where they were, or the other side will hang up.
    So keep two things, the bytes you sent and {!expected}. The order matters:

    + {!receive}, and store what the messages changed.
    + {!save} until nothing is {!unsaved}. That has your answers to them.
    + Store {!expected}. Any earlier, and a crash loses the messages or your answers.
    + {!flush}.

    After a crash anywhere in between, some messages come again. {!Message.again} says
    so, but not whether you had dealt with them. Only something of theirs can, such as
    the [ExecID] (17) of a fill. If you had, but not yet saved your answer, it was never
    sent. So work out what to send from where you stand, not from the message that comes
    in. If the machine may go down too, and not only your program, [fsync] both before
    you {!flush}.

    With [~reset:true] both start afresh: a new file, and 1 for {!expected}. Store the
    two as a pair before that {!flush}. The old {!expected} with the new file would
    pass over messages without a word. Keep the old pair until you are {!Ready}. *)

val save : t -> (Bytes.t -> int -> int -> int) @ local -> unit
(** As {!flush}, but for what hasn't been saved. Append it to a file, in which
    [offset] is where it goes. If that fails halfway, cut the file back to there before
    you try again. After [~reset:true] that is 0 again: see above. The
    file has everything you sent in it, the password in your [Logon] included. *)

val unsaved : t -> int [@@zero_alloc]
(** Bytes waiting for {!save}. *)

val expected : t -> int [@@zero_alloc]
(** The number of the next message from the other side. *)

val next : t -> int [@@zero_alloc]
(** The number of your next message. *)

val restore : t -> sent:string -> expected:int -> int
(** Carry on from there, before anything else. [sent] is everything {!save} gave
    you since both sides last started from 1. If the last message in it is
    incomplete, it was never sent, and is dropped. Returns how many bytes that
    leaves: cut the file to that length before you {!save} more. If [expected] is
    older than it should be, the messages since come again. They say so with
    {!Message.again}.
    @raise Invalid_argument if anything has been sent or received, if [expected < 1],
    or if [sent] can't be from a session with these names, version and header. *)
