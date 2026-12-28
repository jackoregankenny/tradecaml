@@ portable

(** Deterministic synthetic prices: a geometric random walk with
    GARCH(1,1)-style volatility clustering. Bit-for-bit reproducible natively
    and under js_of_ocaml; [bench/compare/data.js] mirrors it. *)

type rng

val rng : int32 -> rng
val next : rng -> float
(** Uniform in [\[0, 1)]. *)

val start_time : float

val walk : ?seed:int32 -> ?start:float -> ?step:float -> ?p0:float -> int ->
  Float.Array.t * Float.Array.t
(** [walk n] gives [n] (time, price) points, one per [step] seconds. *)

val tick : rng -> last:float -> vol:float -> float
(** Next value of a live walk. *)

val bars :
  ?seed:int32 -> ?start:float -> ?step:float -> ?p0:float -> ?sub:int -> int -> Bars.t
(** [bars n]: [n] OHLCV bars, one per [step] seconds with weekends skipped,
    each sampled from [sub] steps of the same walk. *)

val synthetic_trades : ?from:int -> ?until:int -> Bars.t -> Md.Trades.t
(** Made-up trades for bars [\[from,until)], default all. Each path starts
    at the open, visits both extremes and ends at the close, sharing out
    the volume. Prints use the bar start time. O(bars). Invalid_argument
    for invalid ranges, inconsistent or non-finite bars or negative volume. *)

val synthetic_book : Bars.t -> Book.t
(** Made-up orders around the closes of the last [Book.cap] bars.
    O(bars × 1024). Invalid_argument for empty bars or an invalid range. *)

val synthetic_depth : Book.t -> Md.Depth.t -> int -> unit
(** Replace the scratch depth with a made-up snapshot at bar [i] and
    record it. O(rows). Invalid_argument outside the retained range or for a close outside the tick limits. *)
