@@ portable

(** One instrument on a serial event loop. Give the session exclusive write
    access to [depth] and [tape]. Read the book only in [Live], outside a
    decoder. Other states can hide partial writes. The tape stays readable
    across reconnects, including trades appended before a decoder raised.
    Deduplication and filling gaps in the tape belong to the adapter.

    {[
      let s = Session.create clock venue ~depth ~tape in
      Session.on_status s (function
        | Live -> draw depth
        | _ -> hide ());
      Session.start s
    ]} *)

type status =
  | Stopped
  | Connecting
  | Syncing
  | Live
  | Stale
  | Waiting of { until : float; reason : string }
  | Failed of string

type clock = {
  now : unit -> float;
  after : float -> (unit -> unit) -> (unit -> unit);
  random : unit -> float;
}
(** Finite monotone seconds, including [until]. Use durations resolvable
    at this clock's precision. [after delay f] schedules [f] once after
    [delay] seconds (asynchronously even for zero) and returns cancellation.
    [random] supplies uniform samples in [0,1). Clock functions must not raise. *)

type link = {
  opened : unit -> unit;
  closed : string -> unit;
  heard : unit -> unit;
  book : (Resync.t -> unit) -> unit;
  trades : (Trades.t -> unit) -> unit;
}
(** Call [opened] before sending messages. [book] and [trades] count as
    activity themselves. Use [heard] for other traffic such as heartbeats.
    Activity measures stream liveness, not the age of an exchange timestamp.
    Late callbacks, including their decoders, are ignored.

    Supply complete messages. Never retain the decoder's argument. Decoders
    can run after a nested call returns, so capture stable input. A decoder
    exception invalidates the connection. [Failure] and [Invalid_argument]
    retain their message, other exceptions their constructor name. *)

type venue = {
  connect : link -> (unit -> unit);
  snapshot : (((Resync.t -> unit) -> unit) -> (string -> unit) -> (unit -> unit)) option;
}
(** [connect] returns disconnect. [Some request] starts a snapshot fetch on
    open and on loss of sync. [request reply fail] returns cancellation.
    [reply decode] supplies the image. An insufficient reply is retried
    on the same connection within the sync deadline. A failure or timeout
    drops the connection. With [None], send snapshots through [link.book],
    including any replacement needed after a gap.

    Both functions may call back synchronously. Return a non-raising cleanup
    function safe even after completion. If setup raises, it must clean up
    its own resources. *)

type t

val create :
  ?retry:Retry.policy -> ?stale_after:float -> ?snapshot_timeout:float ->
  clock -> venue -> depth:Depth.t -> tape:Trades.t -> t
(** Initially [Stopped]. Allocates one default {!Resync.create} buffer.
    After [stale_after] seconds of silence (default 15), mark [Stale].
    After twice that, reconnect. This also covers a stalled handshake.
    A stream message restores [Live] only with a synced book. A snapshot
    reply alone does not count as stream traffic. [snapshot_timeout]
    (default 10 seconds) bounds each whole period waiting for sync.
    @raise Invalid_argument unless both durations are finite and positive. *)

val start : t -> unit
(** Start from [Stopped] or [Failed] with a fresh retry budget. Otherwise
    no effect. Use {!Retry.default} unless overridden. Automatic retries
    reset to attempt zero only on stream activity after a continuous
    [stale_after] seconds live. *)

val stop : t -> unit
(** Disconnect and cancel all work. Safe to repeat. A later start requires
    a fresh snapshot. Nested calls from observers or decoders are processed
    in order after the current event. A stop immediately disqualifies the
    current link from publishing, but cannot interrupt a running decoder. *)

val status : t -> status
(** O(1). Checks silence even when timer delivery is late. *)

val on_status : t -> (status -> unit) -> unit
(** Replace the observer of future transitions. Observer exceptions are
    ignored. Operations and callbacks cost O(1) plus supplied functions,
    book and tape operations, and any nested events drained before return. *)
