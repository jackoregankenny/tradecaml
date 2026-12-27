@@ portable

(* Rendering and row queries share range, geometry or Profile.va. *)

(** Session profiles: a volume profile (SVP) or a time-price-opportunity
    profile (TPO) for every session in view, drawn inside its session.

    Sessions are UTC days for intraday bars, Monday weeks for bars of a few
    hours to a day, and four-week blocks above that. TPO periods are 30
    minutes of a day, days of a week, or weeks of a block. Finished
    sessions' volume profiles are cached; TPO comes from the bars' range
    summaries, so both cost little per frame. Price rows must satisfy
    [abs (floor (price / step)) < max_int] with at most [max_int / 16] rows.
    Out-of-grid prices raise [Invalid_argument]. *)

type mode = Volume | Tpo
type out : mutable_data

val out : unit -> out

val compute :
  Bars.t -> View.t -> View.rect -> mode:mode -> log:bool -> row_px:float -> min_px:float ->
  line:float -> out -> unit @@ nonportable
(** Profiles of the sessions overlapping the view, when a session is at
    least [min_px] device px wide; otherwise nothing, and {!active} is
    false. SVP rows are shaded along the theme's gradient by how busy they
    are (rising volume cool, falling warm); TPO blocks by period, early to
    late. The value area is drawn stronger and a line marks each POC. *)

val active : out -> bool
val drawn : out -> int
(** Sessions drawn at the last call. *)

val rects : out -> Float.Array.t
val length : out -> int

(** {2 For tests}

    Both row queries require a finite positive step and
    [0 <= i <= j <= Bars.length bars], otherwise [Invalid_argument].
    An empty slice or missing range gives an empty array. *)

val volume_rows : Bars.t -> step:float -> int -> int -> int * float array @@ nonportable
(** [(k0, rows)]: volume of logical bars [\[i, j)] per row from [k0]. *)

val tpo_rows : Bars.t -> step:float -> int -> int -> int * int array @@ nonportable
(** [(k0, counts)]: TPO count per row for the session holding bar [i],
    over bars [\[i, j)]. *)

val session_bounds : Bars.t -> int -> int * int
(** First and end bar of the session holding bar [i]. *)
