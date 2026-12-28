@@ stateless portable

(** A FIX message, read where it arrived.

    A message is only lent to you: it is [local], so the compiler won't let you
    keep it, and its bytes are overwritten by the next. Ask for a field by its
    tag:

    {[
      let on_report (m : Message.t @ local) =
        match Message.kind m with
        | "8" when Message.char m 150 = 'F' ->
            Working.filled orders (Message.int m 11)
              ~price:(Message.scaled m 31 ~places:2) ~lots:(Message.int m 32)
        | _ -> ()
    ]}

    A field that is missing or can't be read raises {!Invalid}. If that comes
    out of the function you gave {!Session.receive}, the session turns the
    message down for you with the reason and the tag, as FIX asks. So read
    what you need first, then act on it.

    Looking up a field is O(f) for the [f] in the message. All but {!string},
    {!to_string} and {!group} are checked [[@zero_alloc]]. *)

type t : mutable_data

exception Invalid of { tag : int; reason : int }
(** [reason] is a FIX [SessionRejectReason] (373), such as 1 for a missing
    field, 5 for a value out of range or 6 for one in the wrong format. Raise
    it yourself to turn a message down for a reason of your own. *)

val kind : t @ local -> string [@@zero_alloc]
(** [MsgType] (35). Allocates the first time a session sees a kind of more than
    one letter. *)

val seq : t @ local -> int [@@zero_alloc]
(** [MsgSeqNum] (34). *)

val sent : t @ local -> int [@@zero_alloc]
(** [SendingTime] (52) in nanoseconds since 1970, UTC. *)

val again : t @ local -> bool [@@zero_alloc]
(** Whether it was sent before, or might have been: [PossDupFlag] (43) or
    [PossResend] (97). A session never gives you the same [seq] twice, but
    after a restart it can't know what you had already handled, and a message
    marked [PossResend] has a new one. *)

(** {1 Fields}

    If a tag comes more than once these read the first. Use {!group} for the
    rest. *)

val has : t @ local -> int -> bool [@@zero_alloc]

val int : t @ local -> int -> int [@@zero_alloc]
val char : t @ local -> int -> char [@@zero_alloc]
val bool : t @ local -> int -> bool [@@zero_alloc]
(** [Y] or [N]. *)

val scaled : t @ local -> int -> places:int -> int [@@zero_alloc]
(** A decimal times 10{^[places]}: with [~places:2], [101.25] is [10125], and so
    is [101.2500]. Never rounds. A digit other than 0 past [places] is reason 5.
    @raise Invalid_argument unless [places] is from 0 to 18. *)

val time : t @ local -> int -> int [@@zero_alloc]
(** A [UTCTimestamp] in nanoseconds since 1970, with up to nine decimals of a
    second. A leap second counts as the one after it. *)

val is : t @ local -> int -> string -> bool [@@zero_alloc]
(** Whether the field is exactly this text. False if it is missing. *)

val string : t @ local -> int -> string
(** A copy. A data field, such as [RawData] (96), may contain any byte. *)

val group : t @ local -> int -> tags:int array -> (t @ local -> unit) @ local -> unit
(** [group m 268 ~tags:[|279; 269; 270; 271|] f] gives [f] each entry of the
    repeating group that [NoMDEntries] (268) counts, as a message with only that
    entry's fields. [tags] are those an entry can have, the one that always comes
    first, first. Fields of a group within the group count too. Does nothing if
    the count is missing or 0. Raises {!Invalid} with reason 16 if there are more
    or fewer entries than it says. *)

val to_string : t @ local -> string
(** For a log: the whole message with [|] between fields. *)
