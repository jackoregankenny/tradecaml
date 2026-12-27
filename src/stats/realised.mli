@@ stateless

(** Annualised historical volatility as a fraction (0.2 means 20%).
    Each kernel writes [dst] at indices [from] through [n-1], reading
    sources from [first] onwards. Reserve all columns up to [n] first.
    A later [from] needs no saved state. O(p + n - from) time, O(1)
    space, including an O(p) warm start.

    {[
      Stats.Realised.close_to_close ~src:prices ~dst:vol ~first:0
        ~p:20 ~periods_per_year:#252. ~from:0 ~n
    ]}

    [Invalid_argument] for [p < 1], negative indices, [from > n],
    non-positive or non-finite periods per year, or [dst] also a source.
    [first >= n] is allowed. All indices and p fit in an int.

    A result needs p consecutive valid observations. Otherwise it is
    NaN. Every price used must be finite and positive, with [L <= H]
    and any current O and C used with them inside the range. A return
    across bars needs the preceding close, even for the first observation.

    Results are [sqrt(periods_per_year * V)]. Below, mean and sample
    variance (denominator p-1) are over those p observations, log is
    natural, [r = log(H/L)], [d = log(C/O)], and P is the prior close. *)

val close_to_close :
  src:Column.t -> dst:Column.t -> first:int -> p:int -> periods_per_year:float# -> from:int -> n:int -> unit
  [@@zero_alloc]
(** [V = var(log(C/P))]. Needs p+1 prices, NaN for p=1.
    Hull, Options, Futures, and Other Derivatives, 10th ed., ch. 15,
    estimating volatility from historical data. *)

val parkinson :
  high:Column.t -> low:Column.t -> dst:Column.t -> first:int -> p:int -> periods_per_year:float# ->
  from:int -> n:int -> unit [@@zero_alloc]
(** [V = mean(r^2) / (4 log 2)]. Defined for p=1.
    Parkinson (1980), The Extreme Value Method for Estimating the
    Variance of the Rate of Return, doi:10.1086/296071. *)

val garman_klass :
  open_:Column.t -> high:Column.t -> low:Column.t -> close:Column.t -> dst:Column.t -> first:int ->
  p:int -> periods_per_year:float# -> from:int -> n:int -> unit [@@zero_alloc]
(** [V = mean(r^2/2 - (2 log 2 - 1) d^2)]. Defined for p=1.
    Garman and Klass (1980), On the Estimation of Security Price
    Volatilities from Historical Data, doi:10.1086/296072. *)

val yang_zhang :
  open_:Column.t -> high:Column.t -> low:Column.t -> close:Column.t -> dst:Column.t -> first:int ->
  p:int -> periods_per_year:float# -> from:int -> n:int -> unit [@@zero_alloc]
(** [V = var(log(O/P)) + k var(d) + (1-k) mean(RS)], where
    [RS = log(H/O) log(H/C) + log(L/O) log(L/C)] and
    [k = 0.34 / (1.34 + (p+1)/(p-1))]. Needs p bars and the preceding
    close, NaN for p=1. Yang and Zhang (2000), Drift-Independent
    Volatility Estimation Based on High, Low, Open, and Close Prices,
    doi:10.1086/209650. *)
