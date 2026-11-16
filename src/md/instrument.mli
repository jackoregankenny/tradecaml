(** What a price and a size mean: the bridge between the float prices of
    charts and feeds and the integer ticks and lots of {!Depth} and [Lob].

    Ticks and lots are [int]s, 32 bits in the browser bundle: keep
    [price /. tick] and [size /. lot] within ±2{^31}. *)

type t = {
  symbol : string;
  tick : float;  (** price per tick *)
  lot : float;  (** size per lot *)
  decimals : int;  (** for price labels *)
  currency : string;
}

val make : ?lot:float -> ?decimals:int -> ?currency:string -> symbol:string -> tick:float -> unit -> t
(** [lot] defaults to 1 and [currency] to [""]. [decimals] defaults to the
    fewest that write [tick] exactly (0.25 → 2, 1/32 → 5), at most 12.
    @raise Invalid_argument unless [tick] and [lot] are positive. *)

val to_ticks : t -> float -> int
(** The nearest tick; halves round away from zero. *)

val of_ticks : t -> int -> float

val to_lots : t -> float -> int
(** The nearest lot, for {!Depth}'s sizes. *)

val of_lots : t -> int -> float
