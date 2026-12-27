@@ portable

(** What a price and a size mean: the bridge between the float prices of
    charts and feeds and the integer ticks and lots of {!Depth} and [Lob].

    Ticks and lots are [int]s, 32 bits in the browser bundle, and are kept
    within [±(max_int lsr 2)], {!Depth}'s price limit: 2{^29} in the
    browser, 2{^60} natively. Choose the lot so sizes fit: 1e-8 BTC lots
    exceed the browser's limit at 6 BTC. All operations are O(1).

    {[
      let es = Instrument.make ~symbol:"ES" ~tick:0.25 () in
      Instrument.to_ticks es 5000.25 (* 20_001 *)
    ]} *)

type t = private {
  symbol : string;
  tick : float;  (** price per tick *)
  lot : float;  (** size per lot *)
  decimals : int;  (** for price labels *)
}
(** Private, so every instrument goes through {!make}'s checks. *)

val make : ?lot:float -> ?decimals:int -> symbol:string -> tick:float -> unit -> t
(** [lot] defaults to 1. [decimals] defaults to the fewest that write
    [tick] exactly (0.25 → 2, 1/32 → 5), at most 12.
    @raise Invalid_argument unless [tick] and [lot] are positive and
    finite. *)

val to_ticks : t -> float -> int [@@zero_alloc]
(** The nearest tick; halves round away from zero.
    @raise Invalid_argument if the result is NaN or beyond the limit. *)

val of_ticks : t -> int -> float

val to_lots : t -> float -> int [@@zero_alloc]
(** The nearest lot, for {!Depth}'s sizes. Raises as {!to_ticks}. *)

val of_lots : t -> int -> float
