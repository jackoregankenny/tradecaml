@@ stateless

(** Signed mid move in price units after each fill. A buy earns [mid - price],
    a sell [price - mid]. Unknown sides keep their row but have no markout
    and never count. Times are finite nondecreasing Unix seconds, separately
    for fills and mids. Use units in which target times, differences, sums
    and size-weighted sums fit floats.

    {[
      let m = Markout.create ~horizons:[| 1.; 10.; 60. |] in
      Markout.add m ~time:0. ~price:100. ~size:2. ~side:Buy;
      Markout.resolve m ~times ~mids ~n;
      Float_u.to_float (Markout.get m ~fill:0 ~horizon:1)
    ]} *)

type t : mutable_data

val create : horizons:float array -> t
(** O(h) for [h] horizons in seconds, indexed in the order supplied.
    @raise Invalid_argument for an empty array or any negative or
    nonfinite horizon. *)

val add : t -> time:float -> price:float -> size:float -> side:Md.Trades.side -> unit [@@zero_alloc]
(** Append a fill. Call {!resolve} even if mids were already available.
    O(1) amortised. At most [max_int] fills (2{^31} - 1 in the browser).
    @raise Invalid_argument on overflow, nonfinite inputs, a decreasing
    time or a nonpositive size. *)

val resolve : t -> times:Column.t -> mids:Column.t -> n:int -> unit [@@zero_alloc]
(** Use the populated prefix of length [n] of two append-only columns.
    Rebuild the study after prepending or editing. Mids are finite or NaN
    (missing). Once the feed reaches [time + horizon], use the last mid
    at or before that target, including any subsequently appended ties.
    Never look ahead across a gap. A missing match or NaN mid gives NaN
    and contributes to neither count nor mean.

    O(h) per call plus O(h * (fills + mids)) over the whole stream for
    the joins. O(h * fills) storage. Only column growth allocates.
    @raise Invalid_argument for negative or decreasing [n]. *)

val length : t -> int [@@zero_alloc]
(** Number of fills. All reads are O(1). Invalid zero-based fill or
    horizon indices raise [Invalid_argument]. *)

val get : t -> fill:int -> horizon:int -> float# [@@zero_alloc]
(** NaN until the horizon is reached or if unavailable. *)

val count : t -> side:Md.Trades.side -> horizon:int -> int [@@zero_alloc]
val mean : t -> side:Md.Trades.side -> horizon:int -> float# [@@zero_alloc]
val weighted_mean : t -> side:Md.Trades.side -> horizon:int -> float# [@@zero_alloc]
(** Plain and size-weighted means over the same [count] fills, NaN if empty. *)
