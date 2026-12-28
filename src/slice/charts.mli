@@ portable

(** Linked charts over one table of trades.

    Every row has an outcome, such as its profit in ticks, and a place in
    each chart: the bar for its time of day, the bar for the spread it paid.
    Select a range of bars in some charts, and every other chart shows only
    the rows inside.

    {[
      (* Two charts: time of day in 3 bars, and side in 2. *)
      let t = Charts.create ~bins:[| 3; 2 |] in
      Charts.add t ~outcome:4. [| 0; 0 |];
      Charts.add t ~outcome:(-6.) [| 2; 0 |];
      Charts.add t ~outcome:2. [| 2; 1 |];
      Charts.select t ~chart:1 ~first:0 ~last:0;
      let #{ rows; total; _ } = Charts.kept t in
      assert (rows = 2 && Float_u.to_float total = -2.)
    ]}

    Count money in ticks or cents. Totals of whole numbers are exact while the
    number of rows times the largest outcome stays under 2{^52}.

    Chart and bar numbers start at zero. Invalid indices raise
    [Invalid_argument]. Reads cost O(1). Only growth allocates on add,
    focus and selection changes. *)

type t : mutable_data

val create : bins:int array -> t
(** [create ~bins] has a chart for each entry, [bins.(c)] bars wide, 1 to
    255. No rows yet and nothing selected. O(total bars).
    @raise Invalid_argument for no charts, or a width out of range. *)

val charts : t -> int
val bins : t -> chart:int -> int

val add : t -> outcome:float -> int array -> unit [@@zero_alloc]
(** [add t ~outcome bars] adds a row in bar [bars.(c)] of chart [c], or [-1]
    if that is unknown: the row is then left out of that chart, and of the
    others while that chart has a selection. The array can be used again.
    Add rows in time order if you use {!Luck}. O(charts) amortised.
    @raise Invalid_argument, changing nothing, for an outcome that is NaN
    or beyond 1e100 either way, the wrong number of bars, one out of range, or a full table. *)

val length : t -> int
(** Rows added, up to [max_int] (2{^31} - 1 in the browser), subject to memory. *)

(** {2 Selecting} *)

val select : t -> chart:int -> first:int -> last:int -> unit [@@zero_alloc]
(** Keep only the rows in bars [first] to [last] of this chart, both
    included. This replaces the chart's last selection and leaves the others
    alone. Moving a selection in one chart costs O(all bars), however many
    rows there are, once {!focus} has prepared it. It adds one set of
    bars per selected bar, at most 255 sets.
    @raise Invalid_argument unless [0 <= first <= last < bins]. *)

val clear : t -> chart:int -> unit [@@zero_alloc]
(** Remove this selection. Same cost as {!select}. *)

val first : t -> chart:int -> int
val last : t -> chart:int -> int
(** The chart's selection. [-1] and [-1] if it has none. *)

val focus : t -> chart:int -> unit [@@zero_alloc]
(** Get ready for the selection in this chart to move: O(rows * charts),
    plus clearing the tables, or O(1) if ready. {!select} and {!clear} do it for you, so call
    this when the pointer arrives and the first drag has nothing to wait
    for. *)

(** {2 Reading} *)

type group = #{ rows : int; total : float#; mean : float#; error : float# }
(** Some rows: how many, the sum of their outcomes, the average, and the
    standard error of that average. The average of no rows is NaN, and so is
    the error of fewer than two. The error treats rows as independent, so it
    is too small for trades that overlap in time. {!Luck} doesn't. *)

val bar : t -> chart:int -> int -> group [@@zero_alloc]
(** The rows in one bar that are inside every {e other} chart's selection.
    A chart's own selection doesn't empty its other bars, so you can see
    where to move it. O(1). *)

val whole : t -> chart:int -> int -> group [@@zero_alloc]
(** Every row in that bar, whatever is selected. O(1). *)

val kept : t -> group [@@zero_alloc]
(** The rows inside every selection. O(1). *)

val all : t -> group [@@zero_alloc]
(** Every row. O(1). *)

(**/**)

(* For [Luck]. Unchecked rows and charts, [missing] for an unknown bar.
   Outcomes here, and their totals and means, are measured from the first
   outcome added. *)
val missing : int
val outcome : t -> int -> float
val place : t -> chart:int -> int -> int
val kept_from_first : t -> group [@@zero_alloc]
val all_from_first : t -> group [@@zero_alloc]
