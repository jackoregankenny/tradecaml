(** A level-2 book: the total size resting at each price on each side, as
    a venue's depth feed reports it.

    Prices are integer ticks and sizes integer lots (see {!Instrument}).
    Each side is a flat int array indexed by price over a window around the
    levels in use, so an update is one store and a ladder reads
    consecutive memory. The best price is kept on every update; when the
    best level is removed, the next is found by scanning outwards.

    Every operation is [[@zero_alloc]] in release builds. A size landing
    outside the window re-centres it on the levels still present, the one
    allocation (see {!Colstore.Grow}), so a price that walks a long way
    doesn't pin memory once the feed removes the levels behind it.

    The book stores what it is told: it doesn't uncross a crossed feed.

    {[
      let d = Depth.create () in
      Depth.set d ~side:Bid ~price:10_000 ~size:5;
      Depth.set d ~side:Bid ~price:9_999 ~size:7;
      Depth.set d ~side:Ask ~price:10_002 ~size:3;
      (* level d Bid 1 = 9_999, cum d Bid 2 = 12 *)
      Depth.set d ~side:Bid ~price:10_000 ~size:0;
      Depth.best_bid d (* 9_999 *)
    ]} *)

type t : mutable_data
type side = Bid | Ask

val create : unit -> t

(** {2 Updates} *)

val set : t -> side:side -> price:int -> size:int -> unit
(** The size at a price; [0] removes the level.
    @raise Invalid_argument for a negative size. *)

val clear : t -> unit
(** Remove every level, before applying a snapshot. *)

(** {2 Reading} *)

val best_bid : t -> int
(** [min_int] when there are no bids. *)

val best_ask : t -> int
(** [max_int] when there are no asks. *)

val size : t -> side -> int -> int
(** At a price; [0] where there is no level. *)

val level : t -> side -> int -> int
(** [level d side k]: the price of the [k]th best level, [0] the best; the
    empty value of {!best_bid} / {!best_ask} past the last. *)

val cum : t -> side -> int -> int
(** [cum d side n]: total size of the [n] best levels. *)

val imbalance : t -> levels:int -> float#
(** [(b - a) / (b + a)] over the [levels] best bids [b] and asks [a]: in
    [\[-1, 1\]], positive when bids outweigh asks, [0] when both are
    empty. *)

val microprice : t -> float#
(** The touch's mid weighted towards the side with less size, in ticks:
    [(bid * ask_size + ask * bid_size) / (bid_size + ask_size)]. [nan]
    when either side is empty. *)

(** {2 Changes} *)

val version : t -> int
(** Counts every {!set} that changed a size, and every {!clear}. *)

val dirty_lo : t -> int
val dirty_hi : t -> int
(** Every price whose size changed since {!clean} lies in
    [\[dirty_lo, dirty_hi\]], so a ladder repaints only those rows. Empty
    ([max_int], [min_int]) when none did. *)

val clean : t -> unit

val footprint : t -> int
(** Bytes held by the two windows. *)
