(** A limit order book and matching engine with price-time priority.

    Prices are integer ticks and quantities integer lots, as on an
    exchange. An incoming order trades against the best opposite price
    first and, at each price, against the oldest resting order first; what
    doesn't trade rests (or not, by its time in force).

    Built to allocate nothing once warmed up, and checked: every operation
    below is [[@zero_alloc]] in release builds. Orders live in a pool of
    flat int arrays with a free list, each price level is a doubly linked
    FIFO through that pool, an open-addressing table maps ids to slots, and
    trades go into a reusable buffer instead of a callback (a closure call
    could allocate). Growing past the capacity is the one exception, in
    {!Colstore.Grow}'s assumed slow paths.

    {[
      let b = Lob.create () in
      ignore (Lob.limit b ~id:1 ~side:Sell ~price:10_050 ~qty:300 ~tif:Day);
      let filled = Lob.limit b ~id:2 ~side:Buy ~price:10_060 ~qty:100 ~tif:Ioc in
      (* filled = 100, one trade at 10_050: the resting order's price *)
      Lob.trade_price b 0
    ]} *)

type t : mutable_data
type side = Buy | Sell

type tif =
  | Day  (** rest whatever doesn't trade *)
  | Ioc  (** immediate or cancel: drop the rest *)
  | Fok  (** fill or kill: trade all of it now, or none *)

val create : ?orders:int -> unit -> t
(** [orders]: initial capacity of the pool (default 4096); it grows. *)

(** {2 Orders}

    Each returns the quantity traded immediately. Ids are the caller's and
    must be unique among resting orders.
    @raise Invalid_argument for a duplicate id or a non-positive quantity. *)

val limit : t -> id:int -> side:side -> price:int -> qty:int -> tif:tif -> int

val market : t -> id:int -> side:side -> qty:int -> int
(** Trades at any price until filled or the other side is empty; never rests. *)

val cancel : t -> id:int -> bool
(** Remove a resting order; false if it isn't resting (filled, cancelled or
    never seen). *)

val amend : t -> id:int -> price:int -> qty:int -> int
(** Change a resting order. Reducing the quantity at the same price keeps
    its place in the queue; a new price or more quantity sends it to the
    back, and a new price that crosses trades like a new order. Amending
    to [qty <= 0], or an order that isn't resting, cancels it (and
    returns 0). *)

(** {2 The book} *)

val best_bid : t -> int
(** Highest resting buy price, [min_int] when there is none. *)

val best_ask : t -> int
(** Lowest resting sell price, [max_int] when there is none. *)

val depth : t -> side -> int -> int
(** Total resting quantity at a price on a side. *)

val level : t -> side -> int -> int
(** [level b side k]: the price of the [k]th best level on a side (0 is the
    best), or [min_int] (bids) / [max_int] (asks) past the last. O(k + gap
    between levels). *)

val resting : t -> int -> int
(** Remaining quantity of a resting order by id, 0 if it isn't resting. *)

val orders : t -> int
(** Resting orders. *)

(** {2 Trades}

    Every trade since the last {!clear_trades}, oldest first. *)

val trades : t -> int
val trade_taker : t -> int -> int
val trade_maker : t -> int -> int
val trade_price : t -> int -> int
val trade_qty : t -> int -> int
val clear_trades : t -> unit
