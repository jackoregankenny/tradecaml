@@ portable

(** First fill of a tiny passive order, anywhere in a recorded day.
    It joins the back of its price queue just after an event and never
    cancels. Assume price-time priority and unchanged order flow.

    Prices are integer ticks strictly between [min_int] and [max_int].
    Event numbers start at zero. Keep the corresponding times separately.
    Ints are 32 bits under js_of_ocaml. The limits are {!capacity} events
    and as many distinct executed prices per side, subject to memory.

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
      Hindsight.rested h ~side:Sell ~price:101;
      Hindsight.touch h ~bid:min_int ~ask:101;
      assert (Hindsight.fill h ~at ~side:Buy ~price:101 = e)
    ]} *)

type side = Buy | Sell
type t : mutable_data

val capacity : int
(** The largest power of two at most [Sys.max_array_length / 2]. *)

val create : unit -> t
(** An empty day. O(1). *)

(** {2 Recording}

    Open one event, report any number of executions, new rests and
    auction prints in any order, then close it with exactly one touch.
    A cancel alone needs only the open and close. The caller is responsible
    for consistency with the book. Recording costs amortised O(1) per
    call. *)

val begin_event : t -> int [@@zero_alloc]
(** Open the next event and return its number in [0 .. capacity - 1]. *)

val executed : t -> side:side -> price:int -> born:int -> unit [@@zero_alloc]
(** A resting maker traded, even partially. Give its side, limit and
    event of last priority acquisition, in [0 .. current event]. *)

val rested : t -> side:side -> price:int -> unit [@@zero_alloc]
(** A new order or remainder joined the book. Include replacements
    losing priority. Omit reductions retaining priority. *)

val crossed : t -> price:int -> unit [@@zero_alloc]
(** Auction at this clearing price. Report maker executions separately
    for queue priority at the clearing tick. *)

val allotted : t -> side:side -> price:int -> born:int -> unit [@@zero_alloc]
(** Like {!executed}, for a maker's part in an auction already reported by
    {!crossed} in an earlier event. Fills the ghosts that were ahead of it
    in its own queue and reaches no other price, as the auction is over. *)

val touch : t -> bid:int -> ask:int -> unit [@@zero_alloc]
(** Close with the best prices after the event, [bid < ask]. Use
    [min_int] for no bid, [max_int] for no ask. *)

val freeze : t -> unit [@@zero_alloc]
(** Refuse any more events. O(1). Queries never write, so a frozen record can
    be read from several domains at once, if they all start after this. *)

val frozen : t -> bool [@@zero_alloc]

(** {2 Queries}

    Query between events. All placement events must be closed. *)

val length : t -> int [@@zero_alloc]
(** Number of closed events, in [0 .. capacity]. O(1). Like {!fill}, raises
    [Invalid_argument] during an unfinished event. *)

val best : t -> at:int -> side:side -> int [@@zero_alloc]
(** Best price resting on [side] just after a closed event, as given to
    {!touch}: [min_int] for no bid, [max_int] for no ask. O(log(N+1)). *)

val marketable : int
(** [-1]. Would take liquidity immediately at placement. *)

val never : int
(** [max_int]. No fill through the last closed event. *)

val fill : t -> at:int -> side:side -> price:int -> int [@@zero_alloc]
(** First fill event strictly after [at], or {!marketable} or {!never}.
    A passive buy fills when a younger buy trades at its tick, a buy
    trades lower, a sell rests at or below it, or an auction clears
    lower. Sells mirror buys. O(log(N+1)) for [N] events. *)

val raster : t -> side:side -> ats:int array -> low:int -> height:int -> dst:int array -> unit [@@zero_alloc]
(** For [W = Array.length ats], write {!fill} at [ats.(x)] and tick
    [low + y] to [dst.(y * W + x)] for [0 <= y < height]. Events must
    be nondecreasing. [low] and every row must be valid ticks. Height
    may be zero. Supply a separate buffer of at least [W * height] ints.
    O(W * height + (W + height + R) log(N+1) + Q), where [R] counts
    distinct first reaches per column (at most one per cell) and [Q]
    counts queue breakpoints traversed in the grid. O(log(N+1)) stack. *)
