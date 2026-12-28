@@ portable

(** Trading strategies the compiler won't let see the future, run against
    a recorded day.

    A strategy is a function from the past to a quote: the bid and the ask
    it wants working now, and how many lots of each. A {!ladder} asks for
    several prices a side. {!run} plays the day to it one event at a time and
    trades its orders by {!Hindsight}'s rules. Each keeps its true place in the
    queue, and trades no more than what reached it there.

    A backtest lies when the strategy knows something it could not have
    known. Types close the usual ways in:

    - Strategies are [stateless]. They cannot read prices from an array,
      book or day they captured, keep anything from one run to the next, or
      consult a clock or random numbers. A run is a function of the
      strategy's parameters and the past.
    - What is recorded for each event must be immutable data. Recording a
      live book, which at replay would show the end of the day at every
      event, does not compile.
    - A {!Sealed} day can be tested on once. The second use does not compile.

    What types can't see is where a number came from. A parameter tuned on a
    day has seen that day, which is why to keep another sealed. Nor do they
    stop a strategy capturing data that can never change, such as a list or a
    string of prices. Even the length of an array is fixed and can be
    read. Keep prices in arrays, or better, only in a day.

    {[
      open Pure

      type seen = { bid : int; ask : int }

      (* Join both sides with [size] lots, never holding more than [limit]
         either way. *)
      let joiner ~size ~limit =
        Blind.strategy ~start:(fun () -> ()) (fun () past ->
          let { bid; ask } = Blind.Past.seen past in
          #{ bid; bid_size = Int.min size (Blind.Past.can_buy past ~limit);
             ask; ask_size = Int.min size (Blind.Past.can_sell past ~limit) })
    ]}

    Prices are {!Hindsight}'s ticks. Times are ints in any unit, such as
    nanoseconds since midnight. *)

val no_bid : int
(** [min_int], the price of no bid at all. *)

val no_ask : int
(** [max_int]. *)

type quote = #{ bid : int; bid_size : int; ask : int; ask_size : int }
(** What a strategy wants working now: prices, and lots still to trade. It
    wants nothing on a side whose size is 0 or less, or whose price is
    {!no_bid} or {!no_ask}. *)

(** {2 Recording}

    Use the recorder and its Hindsight record on one domain until
    finished. For floating-point data use a record such as
    [type tick = { price : float }]. A bare [float] does not have
    kind [immutable_data]. *)

module Recorder : sig
  type ('e : immutable_data) t

  val create : Hindsight.t -> 'e t
  (** Follow a record from its next event on. O(1).
      @raise Invalid_argument if it already has events. *)

  val see : 'e t -> time:int -> 'e -> unit
  (** Call after each event of the Hindsight record is closed and before the
      next is opened: this is what a strategy sees when it happens. Amortised
      O(1). Times may repeat.
      @raise Invalid_argument if not exactly one event was closed since the
      last call, if its best prices have no {!Hindsight.size}, if time runs
      backwards, or after {!finish} or {!split}. *)
end

(** A stretch of recorded events to run strategies against as often as you
    like. It never changes, so any number of domains can use one at once. A
    strategy can't call [length] or {!run}, as neither is [stateless]. *)
module Day : sig
  type ('e : immutable_data) t : immutable_data

  val length : 'e t -> int
end

(** A stretch nobody has seen, for one test of one strategy. *)
module Sealed : sig
  type ('e : immutable_data) t
end

val finish : 'e Recorder.t -> 'e Day.t
(** Everything recorded. O(1). Neither the recorder nor its Hindsight record
    takes any more events, after this or {!split}.
    @raise Invalid_argument if already finished or split. *)

val split : 'e Recorder.t -> from:int -> #('e Day.t * 'e Sealed.t) @ unique once
(** Events before time [from] to study, and the rest sealed. O(log n). With
    [from:min_int] everything is sealed.

    Whoever fed the recorder has the data, so this guards against accident,
    not intent.
    @raise Invalid_argument if already finished or split. *)

(** {2 Strategies} *)

(** What a strategy may look at: everything up to the latest event, and its own
    trading. This is a cursor that moves on with the day, so keep what you
    read, not the cursor. [local] makes sure of it. *)
module Past : sig @@ stateless
  type ('e : immutable_data) t

  val event : 'e t @ local -> int [@@zero_alloc]
  (** The latest event's number in the record. *)

  val time : 'e t @ local -> int [@@zero_alloc]

  val seen : 'e t @ local -> 'e [@@zero_alloc]
  (** What was recorded for the latest event. *)

  val ago : 'e t @ local -> int -> 'e [@@zero_alloc]
  (** [ago p n] is what was recorded [n] events before it. O(1).
      @raise Invalid_argument if [n] is negative or before the record. *)

  val as_of : 'e t @ local -> time:int -> 'e [@@zero_alloc]
  (** The last thing recorded at or before [time], or the first of all if
      nothing is that old. O(log n).
      @raise Invalid_argument if [time] is later than the latest event. *)

  val position : 'e t @ local -> int [@@zero_alloc]
  (** Lots bought less lots sold. *)

  val cash : 'e t @ local -> int [@@zero_alloc]
  (** Ticks received less ticks paid.
      @raise Invalid_argument if it doesn't fit an [int]. *)

  val bid : 'e t @ local -> int [@@zero_alloc]
  (** The bid last asked for, or {!no_bid} if nothing is left of it. It may not
      have reached the exchange yet. Of several, the best with any left. *)

  val bid_size : 'e t @ local -> int [@@zero_alloc]
  (** What is left of it: the lots asked for, less those traded since and those
      refused. Of several, all of them together. *)

  val ask : 'e t @ local -> int [@@zero_alloc]
  val ask_size : 'e t @ local -> int [@@zero_alloc]

  val bid_at : 'e t @ local -> price:int -> int [@@zero_alloc]
  (** What is left of the bid at one price. O(k) for [k] prices wanted. *)

  val ask_at : 'e t @ local -> price:int -> int [@@zero_alloc]

  val can_buy : 'e t @ local -> limit:int -> int [@@zero_alloc]
  (** The largest [bid_size] that can't take the position above [limit],
      whatever trades in the meantime. Lots can trade until the message
      reducing or cancelling them arrives, so this counts them. If the orders
      already sent could pass [limit], how far below zero says by how much.
      A strategy that never bids for more than this never holds more than
      [limit], whatever its delay. [max_int] is no limit.

      This is for one price. Lots a ladder takes off one price can still trade
      after it has added others elsewhere, so it needs {!Quotes.limit}. *)

  val can_sell : 'e t @ local -> limit:int -> int [@@zero_alloc]
  (** The same for the ask, and a position below [-limit]. *)
end

type ('e : immutable_data) strategy : value mod portable contended

val strategy :
  ('e : immutable_data) 's.
  start:(unit -> 's) @ stateless
  -> ('s -> 'e Past.t @ local -> quote) @ stateless
  -> 'e strategy
  @@ stateless
(** [strategy ~start step] makes a fresh state for each run, then calls
    [step state past] after every event for the quote it now wants.
    The state may be mutable. Open {!Pure} so that arithmetic counts as
    stateless. *)

(** What a ladder wants working now, empty at the start of each step. *)
module Quotes : sig @@ stateless
  type t

  val bid : t @ local -> price:int -> lots:int -> unit [@@zero_alloc]
  (** Want this many lots bid at [price], on top of any already asked for there
      in this step. Nothing happens if [lots] is 0 or less, or [price] is
      {!no_bid} or {!no_ask}.
      @raise Invalid_argument if the side's lots no longer fit an [int]. *)

  val ask : t @ local -> price:int -> lots:int -> unit [@@zero_alloc]

  val limit : t @ local -> int -> unit [@@zero_alloc]
  (** Never let the position pass this many lots either way, whatever trades in
      the meantime. New orders are cut to what is certain to fit, the best
      prices served first. Lots already sent count until they trade or their
      cancel arrives, so what was cut can be asked for again later. With 0 only
      orders that close the position are wanted.

      It lasts for this step, and the last one given counts. If it comes down,
      whatever no longer fits is cancelled, the worst prices first, and can
      still trade until the cancel arrives.
      @raise Invalid_argument if negative. *)
end

val ladder :
  ('e : immutable_data) 's.
  start:(unit -> 's) @ stateless
  -> ('s -> 'e Past.t @ local -> Quotes.t @ local -> unit) @ stateless
  -> 'e strategy
  @@ stateless
(** Like {!strategy}, at any number of prices. Each step says everything it
    wants working, and what it leaves out is cancelled:
    {[
      (* [lots] at each of the best [levels] prices. As the market moves, the
         orders it moves towards have been queueing all along. *)
      let layers ~levels ~lots ~limit =
        Blind.ladder ~start:(fun () -> ()) (fun () past quotes ->
          let { bid; ask } = Blind.Past.seen past in
          Blind.Quotes.limit quotes limit;
          if bid > Blind.no_bid && ask < Blind.no_ask then
            for i = 0 to levels - 1 do
              Blind.Quotes.bid quotes ~price:(bid - i) ~lots;
              Blind.Quotes.ask quotes ~price:(ask + i) ~lots
            done)
    ]} *)

(** The same strategy at a real exchange. *)
module Live : sig
  type ('e : immutable_data) t

  val start : ('e : immutable_data). 'e strategy -> Working.t -> limit:int -> 'e t
  (** Start with the position and orders already in the {!Working.t}. From here
      on only report to it and take its messages: orders you {!Working.place}
      there yourself are not held to the limit. The strategy is [stateless], so
      the only way it can send an order is by saying what it wants.

      The position cannot pass [limit] either way, whatever it asks for, as long
      as each order's fills are reported before its end. Use {!Working.no_limit}
      for none. If a ladder sets {!Quotes.limit}, the tighter one counts. Any
      orders already sent can still trade, so the starting position and those
      orders must fit the limit too.
      @raise Invalid_argument for any other negative limit. *)

  val see : 'e t -> time:int -> 'e -> unit
  (** Give the strategy one event and queue its messages in the {!Working.t}.
      First report the exchange's answers and fills there, then after [see]
      send what {!Working.take} gives you. In a {!run} a resting order's
      fill is known with the event that caused it. Live, it usually arrives
      later on a separate connection.

      Times may repeat. To give {!Past} its full history, [see] keeps every
      event and its time, O(n) space for [n] events.

      If the strategy raises or wants a bid at or above its ask, [see]
      raises and queues nothing. The event stays in the past and changes
      to the strategy's state stand. You decide what to do with the orders
      still working.
      @raise Invalid_argument for crossed quotes, or if time runs backwards
      (in which case the strategy never sees the event). *)
end

(** {2 Running}

    {b Reaction time.} [delay] is the time from an event to the moment an
    order sent on seeing it reaches the exchange. Orders sent at event [i]
    take effect just after the last event no later than [time i + delay].
    With no delay, that is just after [i] itself or the last event with the
    same time. Orders arrive in the order sent, the bid first from one event.
    Those that would arrive later than the last event never do.

    {b Changing a quote} sends whatever turns the lots working into the lots
    wanted, and keeps every place in the queue it can:
    - The same price and size sends nothing.
    - Fewer lots at the same price come off the back. The rest keep their
      place.
    - More lots at the same price join the back of the queue. Those already
      there keep their place.
    - A new price moves every lot to the back of its queue.

    So a strategy that always asks for 500 lots tops up behind whatever is
    left each time some trade. The lots that join are a new order each time,
    even in the same breath as a move.

    A ladder does the same at each price it still wants. Orders at the prices it
    no longer wants move to those that need more. Each goes to the best price
    with use for all its lots or, if there is none, to the best that needs any,
    dropping the rest. The best prices and the oldest orders go first, and orders
    left over are cancelled. So when a ladder steps down a tick, only the order
    at the top moves, to the bottom. On each side the messages that make orders
    smaller go first, then moves and cancels, then new orders.

    {b Too late is too late.} A message can only change what is left of its
    order when it arrives. Cutting an order of 5 lots to 2 means trading 2 of
    them in all, so if 3 trade first, the last 2 are cancelled. Move an order
    that has just traded, and nothing happens.
    Other orders are unaffected, so after a cancel, or after topping up what was
    just reduced, more can trade than was ever wanted at once. {!Past.can_buy}
    allows for it.

    {b Trades} are seen with the event that caused them. An order trades only
    what reached it: lots that went to orders behind it or at worse prices, and
    lots that came to rest at its price or through it.

    {b Auctions} are only roughly right. An order trades at its own price, when
    the auction's can only have been better. And where lots at the auction's
    price are recorded as {!Hindsight.allotted} after it, an order cancelled in
    between escapes them.

    {b Taking.} An order that arrives at a price the other side is showing
    trades with the lots there, best price first, as far as its own price goes.
    The rest of it waits at its own price. With [post_only] the whole order is
    refused instead. Either is seen at the next event.

    {b Nothing trades twice.} Nobody in the record notices the strategy's
    orders, so each lot it trades is one that somebody there traded or still
    shows. Two counts at each price stop it having them again:
    - {e Lots gone.} What it took goes on showing but is gone for this run. So
      are lots that came to rest after trading with an order of its own, or
      with people still waiting ahead of one they reached, counting the best
      prices first and nobody at a price they are too dear for. Lots that reach
      none of its orders are taken to rest as the
      record says, even if somebody it kept waiting would have had them.
      Lots that are gone can't be taken, don't fill its waiting orders and
      don't close its position, even if they are reported as
      {!Hindsight.rested} again when a halt ends. The count is what it has
      had, or the fewest shown there since if that is less.
    - {e Lots still waiting.} When an order of its own trades lots that went to
      somebody behind it in the record, they are still waiting here. When they
      trade in turn, somebody else is. They and the strategy's orders stand in
      one queue, best price first and then whoever was there before, and the
      lots that reach an order go first to everyone waiting ahead of it. So
      what a ladder trades at one price comes out of what reaches the next.

      How many a new order would wait behind is remembered at each price until
      that price shows nothing. When people are made to wait, it goes up at the
      last price their event traded at, which for an auction is its clearing
      price, and at any worse price remembered. When an order leaves, its price
      remembers everyone who was ahead of it. An arriving order starts behind the
      most remembered at its price or a better one, or behind everyone ahead of
      the order of its own just before it if they are more, and stays behind them
      even once they are forgotten. So it never waits for more lots than the
      strategy itself has traded.

      Forgetting them favours the strategy. Had they stayed when everybody
      else left the price, they would be ahead of it there again.

    If one event fills both sides, the bid traded first. A Hindsight record
    doesn't keep the order.

    The strategy's own orders change nothing for anyone else, and its bid
    never meets its own ask. *)

(** What one venue charges for one kind of trade. *)
module Fee : sig
  type t : immutable_data

  val per_lot : float -> t
  (** In ticks. Negative for a rebate. *)

  val of_value : float -> t
  (** A fraction of price times lots: [0.0002] is two basis points. Only
      for prices that count ticks from zero. *)
end

module Result : sig
  type t : immutable_data = {
    trades : int;
        (** Fills of any size. Those in a row at one event, side and price count
            once, unless some were [taken] and some not. *)
    bought : int;  (** In lots, like [sold] and [taken]. *)
    sold : int;
    taken : int;  (** How many of those were on arrival, against resting orders. *)
    refused : int;  (** Orders refused as [post_only]. *)
    sent : int;
        (** Messages. Changing a quote takes one for each order added, reduced,
            moved or cancelled. *)
    value : float;  (** Price times lots, summed over every trade, ignoring signs. *)
    taken_value : float;
    cash : int;  (** Ticks received less ticks paid. *)
    closing : int;
        (** Ticks received less ticks paid to close the position after the last
            event by taking what is still there for it, best price first. If
            there isn't enough, the rest is at the last price reached, or with
            nothing there at all, at the strategy's own last trade. 0 if flat. *)
    unclosed : int;
        (** Lots in that rest. [closing] only guesses at them, so don't believe
            the profit of a large position when this isn't 0. *)
  }

  val position : t -> int

  val worth : t -> int
  (** Cash and closing: the profit in ticks before fees.
      @raise Invalid_argument if that doesn't fit an [int]. *)

  val profit : t -> make:Fee.t -> take:Fee.t -> float
  (** {!worth} after fees. Lots that were [taken] pay [take], as does closing
      the position, and the others pay [make].
      {[
        (* 0.30 cents a share to take, 0.20 back for waiting. *)
        Blind.(Result.profit result ~make:(Fee.per_lot (-0.20)) ~take:(Fee.per_lot 0.30))
      ]} *)
end

(** The trades of one run, in order. *)
module Log : sig
  type t

  val create : unit -> t
  val length : t -> int [@@zero_alloc]

  val event : t -> int -> int [@@zero_alloc]
  (** The event that caused it, or for one taken on arrival, the last event
      before it. *)

  val side : t -> int -> Hindsight.side [@@zero_alloc]
  (** The strategy's side. *)

  val price : t -> int -> int [@@zero_alloc]
  val lots : t -> int -> int [@@zero_alloc]

  val taken : t -> int -> bool [@@zero_alloc]
  (** The last five raise [Invalid_argument] outside [0 .. length - 1]. *)
end

val run : ?log:Log.t -> 'e Day.t -> delay:int -> post_only:bool -> 'e strategy -> Result.t
(** Starts flat, with no orders. O(1) for an event that changes nothing. When
    lots reach any order on a side, or its messages arrive, about O(log n) for
    each price the side has orders at, plus the number of those orders, of the
    prices where somebody is remembered, and of the prices between an arriving
    order and the best ones, and for each message, of those behind it about the
    same order. A ladder adds O(k) to every event for its [k] prices a side, and
    up to O(k{^2}) when they change.

    Clears [log], then adds each trade as it happens, so if the strategy raises
    it holds those until then.
    Beyond what the strategy allocates, a run allocates a fixed amount and
    buffer growth.
    @raise Invalid_argument if [delay < 0], before clearing [log], or if the
    strategy wants a bid at or above its ask, or if what it wants on a side and
    what could already trade there, or the cash in the end, don't fit an [int],
    which in JavaScript is at 2{^31}.

    It can be called from any domain, so to compare many strategies, give
    each core some of them:

    {[
      Cores.map ~cores:8 (fun s -> Blind.run day ~delay ~post_only:true s) strategies
    ]} *)

val test : ?log:Log.t -> 'e Sealed.t @ unique once -> delay:int -> post_only:bool -> 'e strategy -> Result.t
(** {!run} on the sealed stretch, which this uses up. The strategy can look
    back to before it began. *)
