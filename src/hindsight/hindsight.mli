@@ portable

(** A recorded day you can go back to. Place an order anywhere in it and see
    when it would have traded, and how much. Or read the displayed book as
    it stood after any event.

    The order joins the back of its price's queue just after an event and is
    never cancelled. Assume price-time priority, and that nobody reacts to it.

    Prices are integer ticks strictly between [min_int] and [max_int].
    Event numbers start at zero. Keep the corresponding times separately.
    Ints are 32 bits under js_of_ocaml. The limits are {!capacity} events
    and as many distinct prices per side, subject to memory.

    Except for {!create}, operations are checked [[@zero_alloc]] in
    release builds, excluding geometric buffer and directory growth.
    Costs assume expected constant-time price probes. Invalid inputs,
    call order or capacity raise [Invalid_argument] before recording
    the offending call or writing output.

    {[
      let h = Hindsight.create () in
      let at = Hindsight.begin_event h in
      Hindsight.touch h ~bid:min_int ~ask:max_int;
      let e = Hindsight.begin_event h in
      Hindsight.rested h ~side:Sell ~price:101 ~lots:300;
      Hindsight.resized h ~side:Sell ~price:101 ~by:300;
      Hindsight.touch h ~bid:min_int ~ask:101;
      assert (Hindsight.fill h ~at ~side:Buy ~price:101 = e);
      assert (Hindsight.fill_lots h ~at ~event:e ~side:Buy ~price:101 = 300);
      assert (Hindsight.size h ~at:e ~side:Sell ~price:101 = 300)
    ]} *)

type side = Buy | Sell
type t : mutable_data

val capacity : int
(** The largest power of two at most [Sys.max_array_length / 2]. *)

val create : unit -> t
(** An empty day. O(1). *)

(** {2 Recording}

    Open one event, report what happened in it in any order, then close it
    with exactly one touch. [lots] are positive. The caller is responsible for
    consistency with the book. Recording costs amortised O(1) per call, except
    the first time {!resized} sees a price.

    {!executed}, {!rested}, {!crossed} and {!allotted} say what would have
    reached somebody waiting. {!resized} says what the book shows. Most events
    need both: an execution of 200 lots at a price also takes 200 from what is
    showing there. A cancel only needs the second. *)

val begin_event : t -> int [@@zero_alloc]
(** Open the next event and return its number in [0 .. capacity - 1]. *)

val executed : t -> side:side -> price:int -> born:int -> lots:int -> unit [@@zero_alloc]
(** A resting maker traded, even partially. Give its side, limit and
    event of last priority acquisition, in [0 .. current event]. *)

val rested : t -> side:side -> price:int -> lots:int -> unit [@@zero_alloc]
(** A new order or remainder joined the book. Include replacements
    losing priority. Omit reductions retaining priority. *)

val crossed : t -> price:int -> unit [@@zero_alloc]
(** Auction at this clearing price, filling every better order whatever its
    size. Report maker executions separately for queue priority at the
    clearing tick. *)

val allotted : t -> side:side -> price:int -> born:int -> lots:int -> unit [@@zero_alloc]
(** Like {!executed}, for a maker's part in an auction already reported by
    {!crossed} in an earlier event. Fills the ghosts that were ahead of it
    in its own queue and reaches no other price, as the auction is over. *)

val resized : t -> side:side -> price:int -> by:int -> unit [@@zero_alloc]
(** The lots showing at a price changed by [by], for any reason. The first
    time for each price costs O(P), for [P] ever shown on that side.
    @raise Invalid_argument if that leaves fewer than none, or more than
    [max_int]. *)

val touch : t -> bid:int -> ask:int -> unit [@@zero_alloc]
(** Close with the best prices after the event, [bid < ask]. Use
    [min_int] for no bid, [max_int] for no ask. While trading is halted say
    there is neither, whatever is showing: nothing can be taken. *)

val freeze : t -> unit [@@zero_alloc]
(** Refuse any more events. O(1). Queries never write, so a frozen record can
    be read from several domains at once, if they all start after this. *)

val frozen : t -> bool [@@zero_alloc]

(** {2 The book}

    Query between events. [at] must be a closed event, and means just after
    it. *)

val length : t -> int [@@zero_alloc]
(** Number of closed events, in [0 .. capacity]. O(1). Like every query, raises
    [Invalid_argument] during an unfinished event. *)

val sized : t -> bool [@@zero_alloc]
(** Does each nonempty best price at the latest touch have positive
    displayed size? True on an empty record. O(1). *)

val best : t -> at:int -> side:side -> int [@@zero_alloc]
(** Best price resting on [side], as given to {!touch}: [min_int] for no bid,
    [max_int] for no ask. O(log N) for [N] events. *)

val size : t -> at:int -> side:side -> price:int -> int [@@zero_alloc]
(** Lots showing at a price, by {!resized}. O(log N). *)

val fewest : t -> from:int -> until:int -> side:side -> price:int -> int [@@zero_alloc]
(** The fewest lots showing at a price after any of the events [from] to
    [until], which are closed and in order. O(log N + c) for [c] changes there
    between them. *)

val next : t -> at:int -> side:side -> price:int -> int [@@zero_alloc]
(** The best price strictly worse than [price] with anything showing, or the
    empty value of {!best} when there is none. To walk the book start from
    {!best}. O(log P), plus O(log N) for each price passed over. *)

(** {2 Orders} *)

val marketable : int
(** [-1]. Would take liquidity immediately at placement. *)

val never : int
(** [max_int]. No fill through the last closed event. *)

val fill : t -> at:int -> side:side -> price:int -> int [@@zero_alloc]
(** The event that first trades with an order placed just after [at], or
    {!marketable} or {!never}. A passive buy fills when a younger buy trades at
    its tick, a buy trades lower, a sell rests at or below it, or an auction
    clears lower. Sells mirror buys. O(log N). *)

val fill_after : t -> at:int -> after:int -> side:side -> price:int -> int [@@zero_alloc]
(** The first event later than [after], itself no earlier than [at], that would
    trade with what is left of that order, or {!never}. It doesn't look at what
    was already showing at [at], so [~after:at] is for an order that has
    taken that. O(log N) if the record keeps price-time priority. *)

val fill_lots : t -> at:int -> event:int -> side:side -> price:int -> int [@@zero_alloc]
(** The most lots a later [event] could have traded with that order: what went
    past it or to those behind it, and what came to rest at its price or
    through it. [0] if the event didn't reach it. [max_int] if an auction
    cleared through it, or if the sum is larger. To follow a large order:
    {[
      let rec work left event =
        if left > 0 && event <> never then begin
          let lots = Int.min left (fill_lots h ~at ~event ~side ~price) in
          Printf.printf "%d lots at event %d\n" lots event;
          work (left - lots) (fill_after h ~at ~after:event ~side ~price)
        end
      in
      work 500 (fill_after h ~at ~after:at ~side ~price)
    ]}
    O(log N + r) for [r] reports in the event. *)

val rest_lots : t -> event:int -> side:side -> price:int -> int [@@zero_alloc]
(** The part of {!fill_lots} that came to rest, for an order on [side] at
    [price] waiting there at the time. O(log N + r). *)

val worst_traded : t -> event:int -> side:side -> int [@@zero_alloc]
(** The worst price at which anybody on [side] traded in an event, the last its
    lots got to: that of an order {!executed} or {!allotted}, or the price an
    auction {!crossed} at. The empty value of {!best} if nobody did.
    O(log N + r). *)

val raster : t -> side:side -> ats:int array -> low:int -> height:int -> dst:int array -> unit [@@zero_alloc]
(** For [W = Array.length ats], write {!fill} at [ats.(x)] and tick
    [low + y] to [dst.(y * W + x)] for [0 <= y < height]. Events must
    be nondecreasing. [low] and every row must be valid ticks. Height
    may be zero. Supply a separate buffer of at least [W * height] ints.
    O(W * height + (W + height + R) log(N+1) + Q), where [R] counts
    distinct first reaches per column (at most one per cell) and [Q]
    counts queue breakpoints traversed in the grid. O(log(N+1)) stack. *)
