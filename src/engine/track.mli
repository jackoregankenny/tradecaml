@@ portable

(** Your own timestamped data on a candle chart: fills, inventory, P&L, a
    theoretical price.

    {[
      let inv = Track.create ~name:"Inventory" ~overlay:false Track.Step in
      Track.add inv ~time:fill_time position;  (* times non-decreasing *)
    ]}

    Points carry times, not bar numbers. Each is drawn inside the slot of
    the bar whose interval holds its time, in proportion: a fill 45 s into
    a 1-minute bar sits three quarters of the way across that candle, so
    it lines up with the candle's high and low. A point after the last
    bar's interval waits until a bar for it arrives; one in a gap between
    bars sits at the earlier bar's right edge; one before the first bar
    sits at its left edge until history arrives in front. *)

type style =
  | Line
  | Step  (** holds each value until the next point: positions, P&L *)
  | Buys  (** a dot per point, in the up colour: buy fills at their price *)
  | Sells  (** a dot per point, in the down colour *)

type t : value mod non_float

val create : name:string -> overlay:bool -> style -> t
(** [overlay]: on the price scale, or in a pane of its own. *)

val name : t -> string
val style : t -> style
val overlay : t -> bool

val add : t -> time:float -> float -> unit
(** @raise Invalid_argument if [time] isn't finite or is before the last point's. *)

val length : t -> int
(** Points added. *)

val sync : t -> Bars.t -> interval:float -> unit
(** Place new points on the bars ([interval]: seconds per bar). Cheap when
    nothing changed; places everything again when the bars are different
    ones, the interval changes, a new bar overlaps a placed point or
    history arrived in front. Non-positive
    intervals and NaN use one second. *)

val placed : t -> Series.t
(** Placed points: x is the position on the bar axis (bar [i] spans
    [\[i - 0.5, i + 0.5)]), y the value. Valid until the next [sync]. *)

val lod : t -> Lod.out
(** The track's line geometry, reset whenever points are placed again. *)
