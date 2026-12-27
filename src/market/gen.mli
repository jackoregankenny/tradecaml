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
