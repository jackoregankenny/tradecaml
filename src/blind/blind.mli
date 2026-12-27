@@ portable

(** Trading strategies the compiler won't let see the future, run against
    a recorded day.

    A strategy is a function from the past to a quote: the bid and the ask
    it wants working now. {!run} plays the day to it one event at a time
    and trades its orders by {!Hindsight}'s rules, so each keeps its true
    place in the queue.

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

      (* Join both sides of the market, holding at most [limit] either way. *)
      let joiner ~limit =
        Blind.strategy ~start:(fun () -> ()) (fun () past ->
          let { bid; ask } = Blind.Past.seen past in
          let held = Blind.Past.position past in
          #( (if held < limit then bid else Blind.no_bid),
             if held > -limit then ask else Blind.no_ask ))
    ]}

    Prices are {!Hindsight}'s ticks. Times are ints in any unit, such as
    nanoseconds since midnight. *)

val no_bid : int
(** [min_int], the bid of a strategy that wants none. *)

val no_ask : int
(** [max_int]. *)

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
      last call, if time runs backwards, or after {!finish} or {!split}. *)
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
  (** Ticks received less ticks paid. *)

  val bid : 'e t @ local -> int [@@zero_alloc]
  (** The bid last asked for, unless it has traded or been refused, in which
      case {!no_bid}. It may not have reached the exchange yet. *)

  val ask : 'e t @ local -> int [@@zero_alloc]

  val buying : 'e t @ local -> int [@@zero_alloc]
  (** Bids that could still trade: at the exchange or on their way, with no
      cancel having reached them. Usually 0 or 1. It is more after cancelling
      one and sending another before the cancel arrives, because then both can
      trade. So the position could reach [position p + buying p] before
      anything new is sent. To hold it at most [limit], bid only if
      {[
        position p + buying p + (if bid p = no_bid then 1 else 0) <= limit
      ]}
      Changing the price of the bid already there adds nothing. *)

  val selling : 'e t @ local -> int [@@zero_alloc]
end

type ('e : immutable_data) strategy : value mod portable contended

val strategy :
  ('e : immutable_data) 's.
  start:(unit -> 's) @ stateless
  -> ('s -> 'e Past.t @ local -> #(int * int)) @ stateless
  -> 'e strategy
  @@ stateless
(** [strategy ~start step] makes a fresh state for each run, then calls
    [step state past] after every event for the bid and the ask it now wants.
    The state may be mutable. Open {!Pure} so that arithmetic counts as
    stateless. *)

(** {2 Running}

    Orders are for one lot, at most one a side.

    {b Reaction time.} [delay] is the time from an event to the moment an
    order sent on seeing it reaches the exchange. Orders sent at event [i]
    take effect just after the last event no later than [time i + delay].
    With no delay, that is just after [i] itself or the last event with the
    same time. Orders arrive in the order sent, the bid first from one event.
    Those that would arrive later than the last event never do.

    {b Changing a quote} sends a message, and a new price goes to the back of
    its queue. Keeping the price sends nothing and keeps the place. If an
    order trades before a message replacing or cancelling it arrives, the
    exchange ignores that message, and any later ones that build on it.

    {b Trades} are seen with the event that caused them. An order that
    arrives at a price the other side is already showing trades there and
    then at the best price, or with [post_only] is refused. Either is seen at
    the next event.

    If one event fills both sides, the bid traded first. A Hindsight record
    doesn't keep the order.

    The strategy's own orders change nothing for anyone else, and its bid
    never meets its own ask. *)

module Result : sig
  type t : immutable_data = {
    bought : int;
    sold : int;
    taken : int;  (** How many of those were on arrival, against a resting order. *)
    refused : int;  (** Orders refused as [post_only]. *)
    sent : int;  (** Messages: new orders, replacements and cancels. *)
    cash : int;  (** Ticks received less ticks paid. *)
    mark : int;
        (** The best price to close the position at after the last event, or if
            nobody was quoting, the strategy's own last trade. 0 if flat. *)
  }

  val position : t -> int

  val worth : t -> int
  (** Cash, and the position closed at [mark]: the profit in ticks before
      fees.
      @raise Invalid_argument if that doesn't fit an [int]. *)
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
  val taken : t -> int -> bool [@@zero_alloc]
  (** The last four raise [Invalid_argument] outside [0 .. length - 1]. *)
end

val run : ?log:Log.t -> 'e Day.t -> delay:int -> post_only:bool -> 'e strategy -> Result.t
(** Starts flat, with no orders. O(n + m log n) for [n] events and [m]
    messages, however long orders rest. Clears [log], then adds each trade as it
    happens, so if the strategy raises it holds those until then.
    Beyond what the strategy allocates, a run allocates a fixed amount and
    buffer growth.
    @raise Invalid_argument if [delay < 0], before clearing [log], or if the
    strategy returns a bid at or above its ask, or if [cash] no longer fits an
    [int], which in JavaScript is at 2{^31} ticks.

    It can be called from any domain, so to compare many strategies, give
    each core some of them:

    {[
      Cores.map ~cores:8 (fun s -> Blind.run day ~delay ~post_only:true s) strategies
    ]} *)

val test : ?log:Log.t -> 'e Sealed.t @ unique once -> delay:int -> post_only:bool -> 'e strategy -> Result.t
(** {!run} on the sealed stretch, which this uses up. The strategy can look
    back to before it began. *)
