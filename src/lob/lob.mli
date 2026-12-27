@@ portable

(** A limit order book with price-time priority. Incoming orders trade at
    the best opposite price first, oldest maker first at each price.
    Prices are integer ticks, quantities integer lots. Ids can be any
    [int], including [min_int]. Ints are 32 bits under js_of_ocaml.

    Each side keeps a sorted index of occupied 16-tick pages. Empty pages
    return to a pool. Space follows peak resting orders and peak buffered
    trades, independent of price gaps. All operations except {!create}
    are checked [[@zero_alloc]] in release builds. Growing the pools,
    index, id table and trade buffer is amortised through {!Colstore.Grow}.

    Costs below assume expected constant-time id probes. [P] is the number
    of live pages on a side. Matching costs O(1) per maker, including
    advancing the best price. Looking up a price costs O(1) on a page
    cache hit, O(log P) otherwise. Adding or removing a page costs O(P)
    to shift index entries, O(1) at the best end after lookup.

    {[
      let b = Lob.create () in
      ignore (Lob.limit b ~id:1 ~side:Sell ~price:10_050 ~qty:300 ~tif:Day);
      let filled = Lob.limit b ~id:2 ~side:Buy ~price:10_060 ~qty:100 ~tif:Ioc in
      assert (filled = 100 && Lob.trade_price b 0 = 10_050 && Lob.resting b 1 = 200)
    ]} *)

type t : mutable_data
type side = Buy | Sell

type tif =
  | Day  (** Rest whatever doesn't trade. *)
  | Ioc  (** Immediate or cancel. Drop the remainder. *)
  | Fok  (** Fill or kill. Trade all of it now, or none. *)

val create : ?orders:int -> unit -> t
(** Initial order capacity (default 4096), rounded up to a power of
    two, at least 16. O(capacity). Let [T] be the largest power of two
    at most [Sys.max_array_length]. The book can hold [T / 16] orders
    and [T] trades, subject to available memory.
    @raise Invalid_argument if [orders] is negative or exceeds [T / 16]. *)

(** {2 Orders}

    {!limit}, {!market} and {!amend} return lots traded immediately.
    New orders require an id absent from the book and [1..max_int] lots.
    A [Day] price must be strictly between [min_int] and [max_int], even
    when crossing. Resting lots per price may total at most [max_int].
    For [Ioc] and [Fok], any [int] price is valid. [max_int] buys and
    [min_int] sells at any price.

    A new [Day] order needs one free order slot at the capacity limit.
    Matching requires room under [T] for one trade per resting order.
    Call {!clear_trades} to reuse that space. Violating these limits
    raises [Invalid_argument] without changing the book or trades. *)

val limit : t -> id:int -> side:side -> price:int -> qty:int -> tif:tif -> int [@@zero_alloc]
(** Matching plus a price lookup and possible page insertion if resting.
    [Fok] also checks each eligible level until enough lots are found. *)

val market : t -> id:int -> side:side -> qty:int -> int [@@zero_alloc]
(** Trade at any price until filled or the other side is empty. Never
    rests. O(1 + trades). *)

val cancel : t -> id:int -> bool [@@zero_alloc]
(** Remove a resting order. False if absent. O(1) plus possible page removal. *)

val amend : t -> id:int -> price:int -> qty:int -> int [@@zero_alloc]
(** Reducing quantity at the same price keeps priority. A new price or
    more lots requeues as a [Day] order, with the same limits and costs
    plus possible removal of the old page. [qty <= 0] cancels. Cancels
    and missing ids ignore [price] and return 0. *)

(** {2 The book}

    O(1) except where noted. *)

val best_bid : t -> int [@@zero_alloc]
(** Highest buy price or [min_int] if empty. *)

val best_ask : t -> int [@@zero_alloc]
(** Lowest sell price or [max_int] if empty. *)

val depth : t -> side -> int -> int [@@zero_alloc]
(** Resting lots at a price, zero if absent. One price lookup. *)

val level : t -> side -> int -> int [@@zero_alloc]
(** [level b side k] is the [k]th best price, counting from zero.
    Negative or past the end gives [min_int] for bids, [max_int] for
    asks. O(1 + levels visited), independent of price gaps. *)

val resting : t -> int -> int [@@zero_alloc]
(** Remaining lots by id, zero if absent. *)

val orders : t -> int [@@zero_alloc]
(** Number of resting orders. *)

(** {2 Trades}

    Trades since the last {!clear_trades}, oldest first. All operations
    take O(1). The four indexed readers raise [Invalid_argument] outside
    [0 .. trades b - 1]. *)

val trades : t -> int [@@zero_alloc]
val trade_taker : t -> int -> int [@@zero_alloc]
val trade_maker : t -> int -> int [@@zero_alloc]
val trade_price : t -> int -> int [@@zero_alloc]
val trade_qty : t -> int -> int [@@zero_alloc]
val clear_trades : t -> unit [@@zero_alloc]
