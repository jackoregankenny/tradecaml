(** A level-2 book: the total size resting at each price, both sides, as an
    exchange's depth feed reports it.

    Prices are integer ticks and sizes integer lots (see {!Instrument}).
    Each side is a flat int array indexed by [price - base], over a window
    around the prices in use. An update is an array store, the best price
    is kept on every change (found by a short scan when the best level
    empties), and reading a ladder is reading consecutive memory.

    Every operation below is [[@zero_alloc]] in release builds. When a
    price falls outside the window, the window is re-centred on the levels
    still present and regrown: that is the one allocation, in an assumed
    slow path (see {!Colstore.Grow}). Levels left behind by a walking price
    don't pin memory once the feed removes them.

    The book stores what it is told: it never uncrosses itself. A feed that
    sends a crossed book gets a crossed [Depth].

    {[
      let d = Depth.create () in
      Depth.set d ~side:Bid ~price:10_000 ~size:5;
      Depth.set d ~side:Ask ~price:10_002 ~size:3;
      Depth.set d ~side:Bid ~price:9_999 ~size:7;
      (* best_bid = 10_000, level d Bid 1 = 9_999, cum d Bid 2 = 12 *)
      Depth.set d ~side:Bid ~price:10_000 ~size:0;
      Depth.best_bid d (* 9_999 *)
    ]} *)

type t : mutable_data
type side = Bid | Ask

val create : ?window:int -> unit -> t
(** [window]: the smallest window, in ticks (default 1024). The first
    {!set} centres it on its price. *)

(** {2 Updates} *)

val set : t -> side:side -> price:int -> size:int -> unit
(** The size at a price; [0] removes the level. O(1), plus a scan from the
    old best price when the best level is removed.
    @raise Invalid_argument for a negative size. *)

val clear : t -> unit
(** Remove every level, before applying a snapshot. O(range in use). *)

(** {2 Reading} *)

val best_bid : t -> int
(** Highest bid, [min_int] when there is none. *)

val best_ask : t -> int
(** Lowest ask, [max_int] when there is none. *)

val size : t -> side -> int -> int
(** Size at a price, [0] when there is no level. *)

val level : t -> side -> int -> int
(** [level d side k]: the price of the [k]th best level ([0] is the best),
    or [min_int] (bids) / [max_int] (asks) past the last. O(k + gaps). *)

val levels : t -> side -> int
(** Number of levels on a side. *)

val cum : t -> side -> int -> int
(** [cum d side n]: total size of the [n] best levels ([0] for [n <= 0]). *)

val imbalance : t -> levels:int -> float#
(** [(b - a) / (b + a)] where [b] and [a] are the sizes of the [levels]
    best bids and asks: in [\[-1, 1\]], positive when bids outweigh asks, [0]
    when both are empty. *)

val microprice : t -> float#
(** The size-weighted mid of the touch, in ticks:
    [(bid * ask_size + ask * bid_size) / (bid_size + ask_size)]. It leans
    towards the side with less size, the side more likely to trade
    through. [nan] when either side is empty. *)

(** {2 Change tracking} *)

val version : t -> int
(** Incremented by every {!set} that changes a size, and by {!clear}. *)

val dirty_lo : t -> int
val dirty_hi : t -> int
(** The prices changed since the last {!clean} lie in
    [\[dirty_lo, dirty_hi\]]; [max_int] and [min_int] when none did. A
    ladder repaints those rows only. *)

val clean : t -> unit

val footprint : t -> int
(** Bytes held. *)
