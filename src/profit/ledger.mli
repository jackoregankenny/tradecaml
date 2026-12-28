@@ portable

(** What you hold, and where the profit on it came from.

    Tell it every price and every trade. It splits your profit into four parts that
    add up to all of it:

    - {b Edge}: how much better than the market price you traded. Buy at 99 when the
      price is 100 and you are 1 up at once. Pay 101 and you are 1 down.
    - {b After}: what the price did in the first few seconds after each trade, on the lots
      you traded. If it often moves against you here, the people you trade with may know
      something you don't.
    - {b Holding}: every other price move, on what you held.
    - {b Fees}: what you paid, as a negative number.

    Each trade is followed on its own, even one that closes a position. Hold five lots, sell
    eight, and see the price rise by 2 at once: that is 16 lost in [After] on the eight,
    and 10 made in [Holding] on the five.

    Traders call the first three spread capture, adverse selection and inventory profit.
    [Edge] and [After] together are a trade's markout.

    {[
      (* One stock, counted in cents. The first 10 seconds count as "after". *)
      let t = Ledger.create ~after:10. ~worth:[| 1. |] in
      Ledger.price t ~time:0. ~stock:0 100.;
      Ledger.trade t ~time:1. ~stock:0 ~lots:5. ~price:99. ~fee:2.;
      Ledger.price t ~time:4. ~stock:0 98.;
      Ledger.price t ~time:60. ~stock:0 103.;
      let is part cents = assert (Float_u.to_float (Ledger.part t part) = cents) in
      is Edge 5.;       (* 5 lots, 1 below the price *)
      is After (-10.);  (* down 2 within 10 seconds *)
      is Holding 25.;   (* then up 5 *)
      is Fees (-2.)
    ]}

    The parts add up to the cash you have taken in, plus what you hold at the
    latest price. With whole numbers this is exact while all intermediate values
    (including positions and sums of young lots) stay within ±2{^53}.

    A stock is anything you trade, numbered from zero. All of them share one
    clock, in seconds, which can't go backwards. *)

type t : mutable_data

type part = Edge | After | Holding | Fees

val create : after:float -> worth:float array -> t
(** One stock for each entry of [worth], which is the money one lot makes when the price
    goes up by 1. A move counts as [After] if the new price comes at most [after] seconds
    after the trade. The first price later than that counts as [Holding] in full, however
    long the gap was, so a jump overnight is [Holding]. O(stocks).
    @raise Invalid_argument for no stocks, an [after] that is negative or not
    finite, or a [worth] that isn't above zero and at most 1e100. *)

val stocks : t -> int

val price : t -> time:float -> stock:int -> float -> unit [@@zero_alloc]
(** The market price now, usually halfway between the best bid and ask. Skip
    this while there is none, and the last one stands. O(1) amortised.
    @raise Invalid_argument, changing nothing, for a missing stock, a price that is NaN or
    beyond 1e100 either way, or a time that isn't finite or is before the last one. *)

val trade : t -> time:float -> stock:int -> lots:float -> price:float -> fee:float -> unit [@@zero_alloc]
(** You bought [lots], or sold them if [lots] is negative. [fee] is money, negative if you
    were paid. [Edge] compares [price] with the last {!price}, so report that first.
    O(1) amortised. Trades at most [after] seconds old take memory, which is reused.
    @raise Invalid_argument, changing nothing, as {!price} does, for zero lots,
    for lots or fees that are NaN or beyond 1e100 either way, or before the
    stock's first {!price}. *)

val carry : t -> stock:int -> lots:float -> unit [@@zero_alloc]
(** Lots that came or went without a trade: yesterday's position, or a transfer. They
    come at the latest price, or the first one if there is none yet, so your profit stays
    the same. Later moves count as [Holding]. O(1).
    @raise Invalid_argument, changing nothing, for a missing stock or lots that are NaN
    or beyond 1e100 either way. *)

val position : t -> stock:int -> float# [@@zero_alloc]
(** Lots held, negative if you have sold more than you had.
    @raise Invalid_argument for a missing stock. *)

(** {2 Reading}

    O(1). In the money that [worth] counts. *)

val part : t -> part -> float# [@@zero_alloc]
(** One part, for every stock together. *)

val part_of : t -> stock:int -> part -> float# [@@zero_alloc]
(** One part, for one stock.
    @raise Invalid_argument for a missing stock. *)

val read : t -> float array -> unit [@@zero_alloc]
(** Write the four parts into an array, in the order above, ready for
    {!Curve.record}.
    @raise Invalid_argument unless it has four places. *)
