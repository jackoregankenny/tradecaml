@@ portable

(** One stock's displayed orders, followed through the day's messages, and
    optionally a {!Hindsight} record of them.

    Three facts about Nasdaq decide who trades when:

    - An order can be shown later than it was entered, and keeps its place by
      entry. Reference numbers are given out in entry order, so an order's
      [born] is the first event whose own reference number is higher, not the
      event that showed it.
    - An order shown at one price may trade at another (message C), in an
      auction or because it was priced to comply with a better quote elsewhere.
      Such a trade says how far the other side reached and is taken to say
      nothing about the queue where the order was shown.
    - While a stock is halted (messages H and h) orders rest without trading,
      even with bids above asks, and nothing placed then is marketable. A
      stock starts halted. When an auction reopens it, some of the executions
      are reported after the print and the trading action, with other messages
      among them. Trading resumes with the first ordinary order message once
      every order priced through the print is known to have gone.

    {b What the feed cannot say.} Whether an order at exactly the auction's
    price was taken, until that is reported. None of 24 reopenings on
    30 December 2019 turned on it. And an order entered but not yet shown when a
    hypothetical one is placed is really ahead of it. If its number is above
    every one shown for the stock so far, nothing gives it away, and it is
    taken to be behind. By other stocks' numbers, such orders were about 0.15%
    of SPY's and 0.26% of TSLA's that day (the README has the commands).

    {[
      let h = Hindsight.create () in
      let s = Itch.Stock.create ~tick:100 ~hindsight:h () in
      (* for each message m of this stock, in file order *)
      if Itch.Stock.apply s m then print_int (Itch.Stock.events s)
    ]} *)

type t

val create : ?tick:int -> ?hindsight:Hindsight.t -> unit -> t
(** O(1). [hindsight] must be empty, and fed only through this stock. Its
    prices are ITCH's divided by [tick] (default 1, $0.0001): 100 makes them
    cents. A price between ticks is recorded so that every order on a tick
    still fills exactly when it should. Bids round down and asks up.
    Displayed shares at the same tick add up, including while halted.
    {!book} keeps ITCH's prices.
    @raise Invalid_argument if [tick < 1] or [hindsight] has events. *)

val apply : t -> Decoder.t -> bool [@@zero_alloc]
(** Apply a decoded message. True if it was an event: an order message, a
    cross, a trading action or Nasdaq's own operational halt (A F E C X D U Q
    H h). Others change nothing. Events are numbered from zero, the same
    numbers as [hindsight]'s. The caller picks out the stock's own messages by
    {!Decoder.locate}.

    Hidden trades (P) are not events: they name no side, so what they say about
    a displayed order is unknown.

    Costs what {!Md.Orders} and {!Hindsight} cost, plus O(log orders) for an
    order shown late, O(k log levels) for a reopening's print with k levels
    priced through it, O(n log n) for n levels when matching resumes, and
    a scan of the orders shown late since that print, at or through its
    price, for a message that may settle it. Buffer growth aside, allocates
    nothing.
    @raise Invalid_argument before changing anything if the message contradicts
    the book, as when the stream has a gap, if it gives a new order the number
    of an earlier one that was the highest when shown, or if [hindsight] is
    full or frozen, or the shares displayed at a tick would overflow. *)

val events : t -> int [@@zero_alloc]

val trading : t -> bool [@@zero_alloc]
(** Released by the last trading action and under no operational halt. False
    before the first trading action, which Nasdaq sends before the day opens. *)

val book : t -> Md.Orders.t [@@zero_alloc]
(** Read-only. [born] is the event giving the order its priority. *)
