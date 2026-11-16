(** Headless view state for a data table: what a browser table and a
    terminal table both render from.

    A table is a {!Schema} of columns over a {!Source}, and a view of it:
    filters and a quick search, a stable multi-column sort, grouping with
    aggregates and a totals row, collapsed groups, a {!Layout} of columns,
    a selection, and a viewport that can follow the tail of a log.
    {!rows} and {!row} map visible positions to source rows and group
    headers; {!version} says which of them to repaint.

    {[
      let t = Datatable.create
          [| Schema.column "sym" Text (Str 0);
             Schema.column "px" (Price { tick = 0.01 }) (Num 0) |] src in
      Datatable.set_sort t [ (1, Desc) ];
      Datatable.set_num t ~row:7 ~col:1 #101.25 ~now:#0.
      (* row 7 moves to its new place in O(log n), without a re-sort *)
    ]}

    {2 Cost}

    Filtered-out and collapsed rows stay in place, marked hidden, so a
    filter or search change is one O(n) pass and never a sort. A sort or
    grouping change re-sorts, O(n log n). Placing an appended or changed
    row is O(log n · keys + 64), and {!row} O(log n + 64).

    [[@zero_alloc]], checked in release builds, growth aside: {!appended}
    (per row), {!changed}, {!set_num}, {!set_text}, filter evaluation, the
    comparisons, {!rows}, {!row}, {!find}, {!version}. Not: the view
    setters (they build state, and a sort or grouping change sorts with
    [Array.stable_sort]); recomputing a group's min, max or last after its
    extreme row leaves (O(group), on the next read); text, export and
    saved views.

    {2 Windowed sources}

    A {!Source.windowed} source isn't held, so its filters, search, sort
    and grouping can't run here. The table keeps them as state for the
    server to read ({!filter}, {!search}, {!sort}, {!groups}, or {!save}),
    drops the cache when they change, and shows rows in source order. *)

type t

type order =
  | Oldest_first  (** source order; following the tail keeps the bottom in view *)
  | Newest_first  (** reverse source order (logs, news); following keeps the top *)

val create : ?order:order -> Schema.column array -> Source.t -> t
(** Places the source's rows.
    @raise Invalid_argument for a column that doesn't fit the source
    ({!Schema.check}). *)

(** {2 Source changes} *)

val appended : t -> unit
(** Place the rows added to the source since the last call. *)

val changed : t -> int -> unit
(** A row's values changed: re-place it. Call it after changing one row and
    before changing the next (a moved row not yet re-placed can mislead the
    search); use {!refresh} for bulk changes. *)

val set_num : t -> row:int -> col:int -> float# -> now:float# -> unit
(** Write a cell through the table: the source is written, a change is
    recorded for flashing at [now], and the row is re-placed if the column
    takes part in a filter, the order or an aggregate. Floats are unboxed
    ([Float_u.of_float]) so the call allocates nothing.
    @raise Invalid_argument for a text column. *)

val set_text : t -> row:int -> col:int -> string -> now:float# -> unit

val refresh : t -> unit
(** Rebuild from the source, O(n log n). Groups come back expanded. *)

(** {2 The view} *)

val set_filter : t -> col:int -> Schema.pred option -> unit
(** One predicate per column; a row must pass all of them.
    @raise Invalid_argument for a predicate that doesn't fit the column. *)

val filter : t -> int -> Schema.pred option

val set_search : t -> string -> unit
(** Every space-separated word must occur (ignoring ASCII case) in one of
    the text columns. [""] for none. *)

val search : t -> string

val set_sort : t -> (int * Schema.dir) list -> unit
(** Columns by priority. Stable: ties keep source order (reversed
    newest-first). [nan] and [""] sort last either way. *)

val sort : t -> (int * Schema.dir) list

val set_group : t -> int list -> unit
(** Group by these columns, outermost first. Groups are ordered by key,
    ascending unless the sort names the column; a header precedes its rows.
    Groups come back expanded. *)

val groups : t -> int list

val set_agg : t -> col:int -> Schema.agg option -> unit
(** The aggregate shown for a column in headers and the totals, over the
    rows that pass the filters; [nan] values are skipped.
    @raise Invalid_argument if it doesn't fit ({!Schema.agg_fits}). *)

(** {2 Visible rows} *)

val rows : t -> int
(** Headers, and the passing rows of expanded groups. *)

val row : t -> int -> int
(** [row t i], [0 <= i < rows t]: the source row at visible position [i]
    ([>= 0]), or [-1 - g] for the header of group [g]. *)

val find : t -> int -> int
(** The visible position of {!row}'s result, -1 if hidden. *)

val version : t -> int -> int
(** Changes when the content at a visible position changes. A renderer
    that remembers [(row t i, version t i)] per slot repaints only the slots
    that differ. *)

(** {2 Groups}

    Group 0 is the whole table: its aggregates are the totals. *)

val group_level : t -> int -> int
(** 1 for the outermost level, 0 for the totals. *)

val group_parent : t -> int -> int
val group_key : t -> int -> string
val agg_value : t -> group:int -> col:int -> float
val collapsed : t -> int -> bool
val set_collapsed : t -> int -> bool -> unit

(** {2 Flash on change} *)

val changed_at : t -> row:int -> col:int -> float
(** The [now] of the cell's last change, [neg_infinity] if none. *)

val change_dir : t -> row:int -> col:int -> int
(** -1 down, 0 text or unchanged, 1 up. *)

(** {2 Columns, viewport, selection} *)

val layout : t -> Layout.t

val set_viewport : t -> top:int -> height:int -> unit
(** The rows on screen; stops following. A windowed source is asked for
    them, and a screen either side. *)

val set_follow : t -> bool -> unit
(** Keep the newest rows in view as rows arrive. When not following, rows
    arriving or leaving above the screen move {!top}, so the rows on screen
    stay put. *)

val top : t -> int

(** Selections are held by entry, so they stay on their rows when the
    table re-sorts. Columns here are display positions. *)

val set_current : t -> int -> unit
(** The current row, by visible position ([-1] for none). *)

val current : t -> int
(** Its visible position, -1 if none or hidden. *)

val select_rows : t -> int -> int -> unit
val select_cells : t -> row_a:int -> col_a:int -> row_b:int -> col_b:int -> unit
val clear_selection : t -> unit
val selected : t -> row:int -> col:int -> bool

(** {2 Text, export, saved views} *)

val cell_text : t -> int -> int -> string
(** [cell_text t entry col], formatted by the column's kind. A header shows
    its key in its level's column and aggregates in aggregated ones. *)

type format = Tsv | Csv

val export : ?selection:bool -> t -> format -> string
(** Column names, then the visible rows (or the selected rows and the
    columns any selected cell is in) in display order, numbers without
    thousands separators; a ["Total"] line when there are aggregates. *)

val save : t -> string
(** Column layout, filters, sort, grouping and aggregates as lines of
    tab-separated text naming columns by name, floats written exactly. *)

val restore : t -> string -> unit
(** Apply a saved view: it replaces filters, sort, grouping and
    aggregates. Unknown columns and lines are skipped; columns it doesn't
    name keep their layout and go after those it does. *)
