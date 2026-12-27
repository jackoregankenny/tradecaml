@@ stateless portable

(** Your own orders in one instrument on one exchange.

    Say what you want working at each price, and it works out the messages,
    keeping every place in the queue it can. Pass on what the exchange
    answers, and it knows what could still trade, however many messages have
    crossed. It opens no connection and reads no clock: you carry the messages.

    {[
      let w = Working.create () in
      Working.want w Buy ~price:99 ~lots:10;
      Working.update w ~limit:50;
      let #{ id; action; side; price; total } = Working.take w in
      assert (action = New && side = Buy && price = 99 && total = 10);
      (* … send it, and hear back. *)
      Working.accepted w id ~price:99 ~left:10;
      Working.filled w id ~price:99 ~lots:4;
      assert (Working.position w = 4 && Working.could_buy w = 6)
    ]}

    Prices are ticks and sizes are lots, both [int]s, which are 32 bits in
    JavaScript. A total too big for one raises [Invalid_argument]. Use a [t] on
    one domain at a time. Unless it says otherwise, an operation costs O(1), and
    all but {!create} and {!iter} are checked [[@zero_alloc]]: a [t] allocates
    only to grow, up to the most orders and messages it has held at once. *)

type t : mutable_data
type side = Buy | Sell

val create : unit -> t

(** {1 What you want}

    Call {!want} for each price, then {!update} once. What you leave out is
    cancelled, so to pull everything, just {!update}. *)

val want : t -> side -> price:int -> lots:int -> unit [@@zero_alloc]
(** Want this many lots working at [price], on top of any already asked for there
    since the last {!update}. Nothing happens if [lots] is 0 or less, or if
    [price] is [min_int] or [max_int]. *)

val discard : t -> unit [@@zero_alloc]
(** Forget what was asked for since the last {!update}. Call it if something
    raises halfway through a ladder, or the next one would be added to it. *)

val no_limit : int
(** [-1]. *)

val update : t -> limit:int -> unit [@@zero_alloc]
(** Queue the messages that turn what will be working, once the exchange has
    accepted everything queued before, into what you want:
    - The same price and size sends nothing.
    - Fewer lots at a price come off the back, starting with the last order sent
      there. The rest keep their place.
    - More lots at a price are a new order. Those already there keep their place.
    - Orders at prices no longer wanted move to those that need more. Each goes
      to the best price with use for all its lots or, if there is none, to the best
      that needs any, dropping the rest. They take turns from the best price down,
      and at one price in the order they were sent there. Those left over are
      cancelled.

    Bids go before asks. On each side fewer lots go first, then moves with the
    cancels among them, then new orders, each from the best price down.

    The position can't pass [limit] lots either way, whatever trades in the
    meantime and whatever the exchange turns down. New orders are cut to what is
    certain to fit, the best prices served first. Lots already sent count until they
    trade or the exchange confirms they are gone, so what was cut can be asked for
    again later. If the limit is lower than last time, whatever no longer fits is
    cancelled, the worst prices first, and can still trade until that arrives.

    O(k) when nothing changes, for [k] prices wanted, and up to O(k{^2} + n) for
    [n] orders when something does.
    @raise Invalid_argument if the best bid wanted is at or above the best ask, or
    if [limit] is negative and not {!no_limit}. Nothing is queued then, and
    nothing is wanted any more. *)

(** {1 One order at a time}

    For a person or a program that decides order by order. These queue one message
    each. {!update} manages every order there is, so on its own it cancels them
    all. Otherwise use one [t] for each way of working. No limit applies, so
    compare [position w + could_buy w + lots] with yours first. *)

val place : t -> side -> price:int -> lots:int -> int [@@zero_alloc]
(** A new order's id. Ids increase, and none is used twice.
    @raise Invalid_argument if [lots <= 0], or if [price] is [min_int] or
    [max_int]. *)

val change : t -> int -> price:int -> lots:int -> unit [@@zero_alloc]
(** Have [lots] more trade, at [price]. For fewer lots at the same price it keeps
    its place. Otherwise it goes to the back of the queue. With 0 lots it is
    cancelled. Nothing happens if that is how it will be anyway, or if it has
    finished.
    @raise Invalid_argument for negative [lots], a price {!place} would refuse,
    or an id above any given out. *)

(** {1 What to send}

    Take the messages in order and send them all on one connection. Once an order
    has finished, any about it that are left are dropped. *)

type action =
  | New  (** Rest [total] lots at [price]. *)
  | Reduce  (** Stay in place, and trade no more than [total] lots in all. *)
  | Move  (** Go to the back of the queue at [price], and trade no more than [total] in all. *)
  | Cancel  (** Take off whatever is left. [total] is what we knew had traded. *)

type message = #{ id : int; action : action; side : side; price : int; total : int }
(** [total] counts what has already traded, as FIX's [OrderQty] and OUCH's
    [Quantity] do. So if lots trade while the message is on its way, there are
    fewer left, not more traded. In a replace, OUCH also counts lots that
    self-match prevention took off, so there you add those.

    [price] is where the order should then rest. If an exchange turned down an
    earlier move, a [Reduce] may leave the order where it was or put it there. The
    answer says which. *)

val unsent : t -> int [@@zero_alloc]

val take : t -> message [@@zero_alloc]
(** @raise Invalid_argument if nothing is {!unsent}. *)

(** {1 What the exchange says}

    Report things in the order they arrive. An exchange answers the messages
    about one order in the order they were sent, so an answer is always to the
    oldest one still waiting. Those sent too late for an order that had
    finished may get no answer.

    The exchange is always right. Once an order has finished, late answers about
    it change nothing, but a fill always counts.
    @raise Invalid_argument for an id above any given out. All but {!closed} and
    {!found} also raise it for an order whose first message hasn't been taken. *)

val accepted : t -> int -> price:int -> left:int -> unit [@@zero_alloc]
(** Its oldest unanswered message took effect, and [left] lots are now working
    at [price]. With none left, it has finished. Pass on the price the exchange
    reports. If it reports none for a [Reduce], that is {!price}. If it isn't the
    price you asked for, the next {!update} asks again. O(m + n) for [m] messages
    about it unanswered and [n] orders at its price.
    @raise Invalid_argument if [left < 0], for a price {!place} would refuse, or
    if every message taken has its answer. *)

val rejected : t -> int -> unit [@@zero_alloc]
(** Its oldest unanswered message was turned down, and changed nothing. A new
    order has finished. Any other is as it was, so the next {!update} asks again:
    if an exchange keeps saying no, stop asking. O(m + n), as {!accepted}.

    Some exchanges then ignore whatever was sent after it, as OUCH does after a
    rejected replace. Use {!found} there instead.
    @raise Invalid_argument if every message taken has its answer. *)

val filled : t -> int -> price:int -> lots:int -> unit [@@zero_alloc]
(** Some of it traded. If that was all it had left, it has finished, and any
    messages about it still on their way came too late. A fill before the first
    answer is also that answer: the new order was accepted.
    @raise Invalid_argument if [lots <= 0]. *)

val dropped : t -> int -> lots:int -> unit [@@zero_alloc]
(** The exchange took lots off it without being asked, to stop it trading with
    another of yours for instance. With none left, it has finished. Before the
    first answer it is also that answer, as a fill is.
    @raise Invalid_argument if [lots <= 0]. *)

val closed : t -> int -> unit [@@zero_alloc]
(** Nothing is left of it, for whatever reason. *)

val found : t -> int -> price:int -> left:int -> unit [@@zero_alloc]
(** This is how it stands, and nothing sent about it is still on its way: after a
    lost connection, say. Messages about it not yet taken are dropped. Fills you
    have yet to report count as [left] here, so report them after this. At a new
    price it counts as the last sent there. With [left:0] this is {!closed}.
    O(m + n), as {!accepted}.
    @raise Invalid_argument if [left < 0], or for a price {!place} would refuse. *)

(** {1 Where you stand} *)

val position : t -> int [@@zero_alloc]
(** Lots bought less lots sold. *)

val bought : t -> int [@@zero_alloc]
val sold : t -> int [@@zero_alloc]

val cash : t -> int [@@zero_alloc]
(** Ticks times lots received, less those paid. At a price of [p] ticks you
    have made [cash w + (position w * p)] in all. *)

val could_buy : t -> int [@@zero_alloc]
(** The most lots that could still be bought by the orders there are. Until the
    exchange answers, an order may be as it last was or as any message since
    asked for, so this counts whichever has the most left. *)

val could_sell : t -> int [@@zero_alloc]

val wanted : t -> side -> int [@@zero_alloc]
(** Lots that will be working once the exchange has accepted everything queued,
    if nothing more trades. *)

val wanted_at : t -> side -> price:int -> int [@@zero_alloc]
(** O(k) for [k] prices wanted. *)

val best : t -> side -> int [@@zero_alloc]
(** The best price with lots {!wanted}: [min_int] if no bids, [max_int] if no asks. *)

(** {2 Each order} *)

val live : t -> int -> bool [@@zero_alloc]
(** Whether it has yet to finish. False for an id never given out. *)

val slot : t -> int -> int [@@zero_alloc]
(** A small number that no other live order has, to keep facts of your own about
    it in an array. It stays the same until the order finishes, and is then used
    again. Slots stay below the most orders there have been at once. This and the
    next five raise [Invalid_argument] unless the order is {!live}. *)

val price : t -> int -> int [@@zero_alloc]
(** Its price when the exchange last answered, or the price it was sent for
    before that. *)

val left : t -> int -> int [@@zero_alloc]
(** How many lots it had left when the exchange last answered, less those that
    have traded since. 0 before the first answer. *)

val traded : t -> int -> int [@@zero_alloc]

val could_trade : t -> int -> int [@@zero_alloc]
(** The most of it that could still trade: its share of {!could_buy} or
    {!could_sell}. {!change} replaces it, so you can ask for this many more lots
    than your limit has room for. *)

val unanswered : t -> int -> int [@@zero_alloc]
(** How many messages about it have no answer yet, whether taken or not. *)

val side : int -> side [@@zero_alloc]
(** Which side an id is on, even once it has finished. *)

val count : t -> int [@@zero_alloc]
(** How many orders are live. *)

val iter : t -> (int -> unit) @ local -> unit
(** Every live order's id, oldest first. Don't change [t] meanwhile, except by
    finishing the order given. *)
