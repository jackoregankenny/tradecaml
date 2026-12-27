@@ portable

(** Level-of-detail polyline extraction (M4).

    Reduces the visible part of a series to at most four vertices per group
    (first, min, max, last), plus one neighbour at each edge. Groups combine
    bins whose centres fall in the same pixel. A bin straddling a pixel edge
    can therefore move an extremum to the adjacent pixel. Bins have power-of-two
    widths no wider than a pixel and are cached per width:
    panning only computes the bins scrolling into view, zooming reuses them
    until the width changes level (and then merges pairs of the finer level's
    bins), and appends only recompute the bins they touch. *)

val break : float
(** A vertex whose x equals [break] (or more) starts a new line. *)

type out : mutable_data

val out : unit -> out

val compute : Series.t -> View.t -> View.rect -> out -> unit
(** Fill [out] with the polyline for the view, in the rect's pixel units.
    The view must have increasing bounds, positive width and finite positive
    horizontal scales in both directions. Empty output for invalid scales
    or a rect left edge of magnitude [2^51] or more. At extreme zoom,
    unresolved bin centres fall back to a scan of the visible points. *)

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
(** Bins taken (or merged) from the cache at the last [compute]. *)

val compute_grouped : Series.t -> View.t -> View.rect -> group:int -> origin:int -> out -> unit
(** For an indexed series (x = bar index; see {!Series.indexed}) drawn
    under candles merged in groups of [group] bars ({!Candles.group}): one
    first/min/max/last stroke per group at the candle's centre, so the line
    lines up with the candles. [origin] sets the alignment modulo [group].
    Raises [Invalid_argument] unless [group] is a positive power of two.
    Uncached and O(visible groups * log group). *)

val stepped : out -> unit
(** Turn the last output into a step line: each vertex holds its y until
    the next vertex's x. *)
