@@ stateless

(** A level-2 book: the total size resting at each price on each side, as
    a venue's depth feed reports it.

    Prices are integer ticks and sizes integer lots (see {!Instrument}).
    Each side is a power-of-two ring of ints indexed by [price land mask],
    covering the levels in use, so an update is one store, a ladder reads
    consecutive memory, and a price drifting within the ring allocates
    nothing. The best price is kept on every update; when the best level
    is removed, the next is found by scanning outwards.

    Memory is bounded by [max_span]: a side holds the levels within that
    many ticks of its best. An insert further behind is dropped; an insert
    that improves the best by enough evicts the levels it leaves that far
    behind. Both are counted by {!dropped}, so a stub bid at one tick on a
    0.01-tick market costs a counter, not 20 million slots. A ring grows
    (the one allocation, through {!Colstore.Grow}) only while the span in
    use outgrows it, up to [8 * max_span] bytes a side.

    The book stores what it is told: it doesn't uncross a crossed feed.

    {[
      open Md
      let d = Depth.create () in
      Depth.set d ~side:Bid ~price:10_000 ~size:5;
      Depth.set d ~side:Bid ~price:9_999 ~size:7;
      Depth.set d ~side:Ask ~price:10_002 ~size:3;
      (* level d Bid 1 = 9_999, cum d Bid 2 = 12 *)
      Depth.set d ~side:Bid ~price:10_000 ~size:0;
      Depth.best_bid d (* 9_999 *)
    ]}

    Every function below is [[@zero_alloc]] in release builds, except
    {!create}, {!create_sparse} and {!footprint}. "Gap" below is the number of empty prices
    a scan crosses. *)

type t : mutable_data
type side = Bid | Ask

val create : ?max_span:int -> unit -> t
(** [max_span] (default 65,536 ticks) is rounded up to a power of two.
    @raise Invalid_argument unless it is in [\[1, 2{^30}\]]. *)

val create_sparse : unit -> t
(** O(1). Keep all prices, even across wide gaps. Memory follows the peak
    level count. In this mode the following costs override those below:
    for n levels, [size], [next], [microprice] and updates take O(log n),
    inserting or deleting a level O(n), [level] and [clear] O(1), [cum]
    and [imbalance] O(levels requested). [dropped] stays zero.
    [set] also raises Invalid_argument above [Sys.max_array_length] levels per side. *)

(** {2 Updates} *)

val set : t -> side:side -> price:int -> size:int -> unit [@@zero_alloc]
(** The size at a price; [0] removes the level. O(1), plus the gap to the
    next level on best removal, or O(span) on trim, growth or eviction.
    @raise Invalid_argument for a negative size, or a price beyond
    [±(max_int lsr 2)]. *)

val clear : t -> unit [@@zero_alloc]
(** Remove every level, before applying a snapshot. O(span in use). *)

(** {2 Reading} *)

val best_bid : t -> int [@@zero_alloc]
(** [min_int] when there are no bids. *)

val best_ask : t -> int [@@zero_alloc]
(** [max_int] when there are no asks. *)

val size : t -> side -> int -> int [@@zero_alloc]
(** At a price; [0] where there is no level. O(1). *)

val count : t -> side -> int [@@zero_alloc]
(** The number of levels. *)

val next : t -> side -> int -> int [@@zero_alloc]
(** [next d side p]: the best level strictly worse than [p], or the empty
    value of {!best_bid} / {!best_ask} when there is none. A ladder walks
    [best], [next best], ... : O(gap) a step. *)

val level : t -> side -> int -> int [@@zero_alloc]
(** [level d side k]: the price of the [k]th best level, [0] the best; the
    empty value of {!best_bid} / {!best_ask} past the last. O(k + gap):
    to walk levels in order, use {!next}. *)

val cum : t -> side -> int -> int [@@zero_alloc]
(** [cum d side n]: total size of the [n] best levels. O(n + gap).
    @raise Invalid_argument if the total exceeds [max_int] lots. *)

val imbalance : t -> levels:int -> float# [@@zero_alloc]
(** [(b - a) / (b + a)] over the [levels] best bids [b] and asks [a]: in
    [\[-1, 1\]], positive when bids outweigh asks, [0] when both are
    empty. Summed in floats, so it has no int limit. *)

val microprice : t -> float# [@@zero_alloc]
(** The touch's mid weighted towards the side with less size, in ticks:
    [(bid * ask_size + ask * bid_size) / (bid_size + ask_size)]. [nan]
    when either side is empty. *)

(** {2 Changes}

    Each reader keeps the {!version} it last drew, so a ladder and a
    recorder on one book don't share state. *)

val version : t -> int [@@zero_alloc]
(** Counts every {!set} that changed a size, every {!clear}, and every
    eviction. Wraps after [max_int]. Check changes before a full counter
    cycle (2{^32} increments in the browser). *)

val changed_lo : t -> since:int -> int [@@zero_alloc]
val changed_hi : t -> since:int -> int [@@zero_alloc]
(** Every price whose size changed after version [since] lies in
    [\[changed_lo, changed_hi\]], so a ladder repaints only those rows.
    Empty ([max_int], [min_int]) when none did; everything ([min_int],
    [max_int]) after a {!clear}, an eviction, or more than 64 changes.
    O(changes since). *)

val dropped : t -> int [@@zero_alloc]
(** Levels dropped or evicted for lying [max_span] or more behind the
    best. Nonzero means the far book is incomplete. *)

val footprint : t -> int
(** Bytes held by both sides’ price and size arrays. *)
