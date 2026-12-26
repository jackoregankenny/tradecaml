(** One stock's displayed orders, followed through the day's messages, and
    optionally a {!Hindsight} record of them.

    Three facts about Nasdaq decide who trades when:

    - An order can be shown later than it was entered, and keeps its place by
      entry. Reference numbers are given out in entry order, so an order's
      [born] is the first event whose own reference number is higher, not the
      event that showed it.
    - An order shown at one price may trade at another (message C): priced to
      comply with a better quote elsewhere, it is displayed a tick back from
      where it can trade. It was never in the queue it was shown in, so its
      trade says how far the other side reached and nothing about that queue.
    - While a stock is halted (message H) orders rest without trading, even
      with bids above asks. Nothing placed then is marketable, and it waits
      for the reopening.

    With these, none of 233,297 trades in six busy stocks on 30 December 2019 goes
    to an order with an older one waiting at its price. Up to 11:20, 2 to 7%
    of a stock's trades seem to if the first two are ignored.

    {[
      let h = Hindsight.create () in
      let s = Itch.Stock.create ~tick:100 ~hindsight:h () in
      (* for each message m, decoded in file order, with this stock's locate *)
      if Itch.Stock.apply s m then Column.push times (float (Itch.timestamp m) *. 1e-9)
    ]} *)

type t

val create : ?tick:int -> ?hindsight:Hindsight.t -> unit -> t
(** O(1). [hindsight] must be empty, and fed only through this stock. Its
    prices are ITCH's divided by [tick] (default 1, $0.0001): 100 makes them
    cents. A price between ticks is recorded so that every order on a tick
    still fills exactly when it should. {!book} keeps ITCH's prices.
    @raise Invalid_argument if [tick < 1]. *)

val apply : t -> Decoder.t -> bool [@@zero_alloc]
(** Apply a decoded message. True if it was an event: an order message a
    cross or a trading action (A F E C X D U Q H). Others change nothing. Events are numbered from
    zero, the same numbers as [hindsight]'s. The caller picks out the stock's
    own messages by {!Decoder.locate}.

    Hidden trades (P) are not events: they name no side, so what they say about
    a displayed order is unknown.

    Costs what {!Md.Orders} and {!Hindsight} cost, plus O(log orders) for an
    order shown late. Buffer growth aside, allocates nothing.
    @raise Invalid_argument if the message contradicts the book, as when the
    stream has a gap, before changing anything. *)

val events : t -> int [@@zero_alloc]

val trading : t -> bool [@@zero_alloc]
(** As of the last trading action, true before any. *)

val book : t -> Md.Orders.t [@@zero_alloc]
(** Read-only. [born] is the event giving the order its priority. *)
