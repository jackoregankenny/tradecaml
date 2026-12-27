@@ portable

(** Keep a {!Depth} book in step with a venue using snapshots and numbered
    diffs. The caller supplies complete messages from one sequence space
    and gives this session exclusive write access to the book.

    {[
      let d = Depth.create () in
      let t = Resync.create d in
      Resync.snapshot t ~seq:40;
      Resync.level t Bid ~price:20_000 ~size:12;
      Resync.commit t;
      Resync.synced t && Resync.seq t = 40
    ]}

    Send a header ({!diff} or {!snapshot}), zero or more {!level}s, then
    {!commit}. A new header interrupts any unfinished message and asks
    for a fresh snapshot before processing the new header. A decoder
    must never commit a truncated payload: omit the commit or {!reset}.
    Stray levels and commits, including after a reset, do nothing.

    Sequence numbers are signed [int]s (32 bits in the browser), ordered
    without wrap. Subtract a base for larger ids and reset before changing
    bases. Every operation except {!create} is [[@zero_alloc]] and O(1)
    plus the stated book and replay costs. *)

type t : mutable_data

val create : ?messages:int -> ?levels:int -> Depth.t -> t
(** Start waiting, with {!wanted} [= 1]. Allocate space for [messages]
    diffs (default 4,096) and [levels] total levels (default 65,536).
    O(messages + levels).
    @raise Invalid_argument unless both are positive valid array lengths. *)

val depth : t -> Depth.t [@@zero_alloc]
(** The supplied book. Read it only while {!synced}. *)

(** {2 Messages} *)

val diff : t -> first:int -> last:int -> unit [@@zero_alloc]
(** Updates [\[first, last\]], giving the absolute size after [last]
    of every level touched in that range. Discard duplicates and late
    diffs, apply contiguous or overlapping diffs in place, and request a
    snapshot on a gap.

    [last < first] is a decoding fault. It counts as a gap, and the book
    stays hidden until a snapshot reaches [last] or the session is
    {!reset}, so a fault shows as a missing book, never a wrong one.

    While waiting, buffer a contiguous chain in arrival order. A gap
    or full message buffer restarts the chain at this diff. Exhausting
    level space discards the chain including the open diff. Both cases
    request a snapshot covering the lost updates. *)

val snapshot : t -> seq:int -> unit [@@zero_alloc]
(** The entire book as of [seq]. Ignored while synced. If it predates
    missing updates, request a newer one. Otherwise clear the book in
    O(span in use) and begin loading. *)

val level : t -> Depth.side -> price:int -> size:int -> unit [@@zero_alloc]
(** Absolute lots at a tick price, 0 to remove. Costs {!Depth.set} when
    applied. Dropping or evicting levels for lack of span prevents sync:
    size the book to hold the feed, including intermediate updates.
    @raise Invalid_argument for an invalid {!Depth.set} price or size in
    an accepted message. This aborts the message and requests a snapshot
    so that a later commit cannot publish a partial book. *)

val commit : t -> unit [@@zero_alloc]
(** Finish a complete message. A snapshot replays every buffered diff
    ending after its sequence, including any overlapping diff, in
    O(buffered messages) plus one {!Depth.set} per replayed level. *)

val reset : t -> unit [@@zero_alloc]
(** Disconnect: cancel the open message, discard the buffer and request
    a snapshot. Ignore any subsequent traffic from the old connection
    at the source. *)

(** {2 State} *)

val synced : t -> bool [@@zero_alloc]
(** True only when the book represents a complete sequence. False
    throughout in-place writes, including a live diff before commit. It
    says the book is consistent, not that it is recent: a silent
    connection stays synced. Watch the time of the last message too. *)

val seq : t -> int [@@zero_alloc]
(** Last published update. Meaningful only while {!synced}. *)

val wanted : t -> int [@@zero_alloc]
(** Snapshot request counter. After processing a message, fetch a snapshot
    if unsynced and this differs from the last request served. Retry a
    lost response at the source. Counters wrap after [max_int]. *)

val gaps : t -> int [@@zero_alloc]
(** Sequence gaps and malformed ranges, including breaks in the buffer. *)

val stale : t -> int [@@zero_alloc]
(** Diffs dropped as duplicates or late. *)

val buffered : t -> int [@@zero_alloc]
(** Complete diffs waiting in the buffer. *)
