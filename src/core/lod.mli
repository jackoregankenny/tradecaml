(** Level-of-detail polyline extraction (M4).

    Reduces the visible part of a series to at most four vertices per pixel
    column (first, min, max, last), which renders identically to drawing every
    point. Column bins are pinned in data space, so panning is shimmer-free
    and bins are cached: panning at a fixed zoom only computes the columns
    scrolling into view, and appends only recompute the columns they touch.
    Steady state allocates nothing. *)

val break : float
(** A vertex whose x equals [break] (or more) starts a new line. *)

type out

val out : unit -> out

val compute : Series.t -> View.t -> View.rect -> out -> unit
(** Fill [out] with the polyline for the view, in the rect's pixel units. *)

val set_log : out -> bool -> unit
(** Log price scale: map y through {!View.log_y} before drawing, the view's
    y range being in log units. Non-positive values become gaps. *)

val points : out -> Float.Array.t
(** Interleaved x, y. Valid until the next [compute]. *)

val length : out -> int
(** Number of vertices in [points]. *)

val visible : out -> int
(** Data points inside the view at the last [compute]. *)

val reduced : out -> bool
(** Whether M4 reduction was applied. *)

val reused : out -> int
(** Columns taken from the cache at the last [compute]. *)

val compute_grouped : Series.t -> View.t -> View.rect -> group:int -> origin:int -> out -> unit
(** For an indexed series (x = bar index; see {!Series.indexed}) drawn
    under candles merged in groups of [group] bars ({!Candles.group}): one
    first/min/max/last stroke per group at the candle's centre, so the line
    lines up with the candles. Uncached and O(visible groups * log group). *)

val stepped : out -> unit
(** Turn the last output into a step line: each vertex holds its y until
    the next vertex's x. *)
