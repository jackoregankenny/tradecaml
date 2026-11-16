(** What a price and a size mean: the bridge between float prices (charts,
    feeds) and the integer ticks and lots of {!Depth} and [Lob].

    Ticks and lots are [int]s, which are 32 bits in the browser bundle: keep
    [price /. tick] and [size /. lot] within ±2{^31}. *)

type t = {
  symbol : string;
  tick : float;  (** price per tick, > 0 *)
  lot : float;  (** size per lot, > 0 *)
  decimals : int;  (** for price labels *)
  currency : string;
}

val make : ?lot:float -> ?decimals:int -> ?currency:string -> symbol:string -> tick:float -> unit -> t
(** [lot] defaults to 1, [currency] to [""], and [decimals] to the fewest
    that write [tick] exactly (0.25 → 2, 1/32 → 5), at most 12.
    @raise Invalid_argument unless [tick] and [lot] are positive. *)

val decimals_of : float -> int
(** The fewest decimals that write a step exactly, at most 12. *)

val to_ticks : t -> float -> int
(** Nearest tick; halves round away from zero. *)

val of_ticks : t -> int -> float

val to_lots : t -> float -> int
(** Nearest lot, as {!to_ticks}. *)

val of_lots : t -> int -> float
