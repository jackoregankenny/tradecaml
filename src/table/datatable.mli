@@ portable

(** Headless view state for a data table: what a browser table and a
    terminal table both render from.

    A table is a {!Schema} of columns over a {!Source}, and a view of it:
    filters and a quick search, a stable multi-column sort, grouping with
    aggregates and a totals row, collapsed groups, and a viewport that can
    follow the tail of a log. {!rows}, {!row} and {!window} map visible
    positions to source rows and group headers; {!version_of} says which
    of them to repaint. Column layout ({!Layout}), selection
    ({!Selection}), export ({!Export}) and saved views ({!Saved}) are
    separate modules over this one.

    {[
      let t = Datatable.create
          [| Schema.column "sym" Text (Str 0);
             Schema.column "px" (Price { tick = 0.01 }) (Num 0) |] src in
      Datatable.set_sort t [ (1, Desc) ];
      Datatable.set_num t ~row:7 ~col:1 #101.25
      (* row 7 moves to its new place in O(log n), without a re-sort *)
    ]}

    {2 Cost}

    Filtered-out and collapsed rows stay in place, marked hidden, so a
    filter or search change is one O(n) pass and never a sort. A sort or
    grouping change re-sorts, O(n log n). Placing an appended or changed
    row is O(log n · keys + 64), amortised: one placement in about 32
    splits a block, O(n / 64). {!row} is O(log n + 64); {!window} is one
    such descent for the whole screen.

    [[@zero_alloc]], checked in release builds, growth aside: {!appended}
    (per row), {!changed}, {!set_num}, {!set_text}, filter evaluation, the
    comparisons, {!rows}, {!row}, {!window}, {!find}, {!version_of}. Not:
    the view setters (they build state, and a sort or grouping change
    sorts with [Array.stable_sort]); recomputing a {e stale} group (O(group),
    on its next read: after its min, max or last row leaves with nothing as
    extreme replacing it, after more removals than it has rows, or after
    a removal leaves a non-finite sum); text.

    {2 Limits}

    Rows are never removed. A group that empties keeps its id until the
    next {!set_group} or {!refresh}, so grouping on a key that keeps
    changing grows until then; refresh now and then. *)

type t

type order =
  | Oldest_first  (** source order; following the tail keeps the bottom in view *)
  | Newest_first  (** reverse source order (logs, news); following keeps the top *)

val create : ?order:order -> ?block:int -> Schema.column array -> Source.t -> t
(** Places the source's rows. [block] (default 64, at least 4) is the
    entries per block. The initial pool of eight blocks must fit in
    [Sys.max_array_length] entries.
    @raise Invalid_argument for a column that doesn't fit the source
    ({!Schema.check}), two columns with one name or an invalid block size. *)

val columns : t -> Schema.column array
(** A fresh copy of the schema, O(columns). *)

(** {2 Source changes} *)

val appended : t -> unit
(** Place the rows added to the source since the last call. *)

val changed : t -> int -> unit
(** A row's values changed: re-place it. Call it after changing one row and
    before changing the next (a moved row not yet re-placed can mislead the
    search); use {!refresh} for bulk changes. Unplaced rows are ignored. *)

val set_num : t -> row:int -> col:int -> float# -> unit
(** Write a cell through the table: the source is written and the row is
    re-placed if the column takes part in a filter, the order or an
    aggregate. Writing the value the cell holds does nothing. The float is
    unboxed ([Float_u.of_float]) so the call allocates nothing.
    @raise Invalid_argument for a text column or an unknown source row or column. *)

val set_text : t -> row:int -> col:int -> string -> unit
(** As {!set_num}, for a text column. *)

val refresh : t -> unit
(** Rebuild from the source, O(n log n). Groups come back expanded. *)

val sync : t -> first_edit:int -> unit
(** Catch up with a source whose rows from [first_edit] on are new or
    changed ([max_int]: no edits), as studies such as [Micro.Sweeps]
    report. Costs {!changed} and {!appended} when only the last row and
    what follows it moved, the usual live case, and {!refresh} otherwise. *)

(** {2 The view} *)

type view = {
  filters : Schema.pred option array;  (** one per column; a row must pass all *)
  search : string;
  sort : (int * Schema.dir) list;
  groups : int list;
  aggs : Schema.agg option array;  (** one per column *)
}

val view : t -> view

val set_view : t -> view -> unit
(** Replace the whole view, with one rebuild. Groups come back expanded.
    @raise Invalid_argument as the setters below do, leaving the view unchanged. *)

val set_filter : t -> col:int -> Schema.pred option -> unit
(** @raise Invalid_argument for a predicate that doesn't fit the column. *)

val set_search : t -> string -> unit
(** Every space-separated word must occur (ignoring ASCII case) in one of
    the text columns. [""] for none. *)

val set_sort : t -> (int * Schema.dir) list -> unit
(** Columns by priority. Unknown columns are skipped. Stable: ties keep source order (reversed
    newest-first). [nan] and [""] sort last either way. *)

val set_group : t -> int list -> unit
(** Group by these columns, outermost first. Groups are ordered by key,
    ascending unless the sort names the column; a header precedes its rows.
    Unknown columns are skipped. Groups come back expanded, with new ids ({!group_epoch}). *)

val set_agg : t -> col:int -> Schema.agg option -> unit
(** The aggregate shown for a column in headers and the totals, over the
    rows that pass the filters. [Count] counts rows, [Last] uses the
    newest passing row even if missing, other aggregates skip [nan].
    A weighted mean with zero total weight is [nan]. Sums and products
    may overflow even for finite values.
    @raise Invalid_argument if it doesn't fit ({!Schema.agg_fits}). *)

(** {2 Visible rows}

    An {e entry} is a source row ([>= 0]) or the header of group [g]
    ([-1 - g]). *)

val rows : t -> int
(** Headers, and the passing rows of expanded groups. *)

val row : t -> int -> int
(** The entry at a visible position.
    @raise Invalid_argument outside [\[0, rows t)]. *)

val window : t -> top:int -> int array -> int
(** [window t ~top buf]: the entries from visible position [top] into
    [buf], as many as fit; returns how many. Returns zero past the end.
    @raise Invalid_argument for a negative [top]. *)

val find : t -> int -> int
(** An entry's visible position, -1 if hidden or unknown. *)

val version_of : t -> int -> int
(** Changes whenever what an entry shows changes: a row's values, a
    header's aggregates or state. A renderer that remembers
    [(entry, version_of)] per slot repaints only the slots that differ, and
    flashes a cell when the entry is the same and its text is not.
    Versions wrap after 2{^31} changes on JavaScript: compare them with
    [<>] only.
    @raise Invalid_argument for an entry that doesn't exist. *)

(** {2 Groups}

    Group 0 is the whole table: its aggregates are the totals.
    Level, parent and key queries raise [Invalid_argument] for unknown
    groups. The totals have parent -1 and no key (also [Invalid_argument]). *)

val group_level : t -> int -> int
(** 1 for the outermost level, 0 for the totals. *)

val group_parent : t -> int -> int
val group_key : t -> int -> string

val group_epoch : t -> int
(** Counts regroupings: a group id from an earlier epoch means nothing. *)

val agg_value : t -> group:int -> col:int -> float
(** @raise Invalid_argument for a group or column that doesn't exist. *)

val collapsed : t -> int -> bool
val set_collapsed : t -> int -> bool -> unit
(** The totals and unknown groups are never collapsed. Setting them has no effect. *)

(** {2 Viewport} *)

val set_viewport : t -> top:int -> height:int -> unit
(** The rows on screen. Stops following, clamps [top] to a visible
    position (0 if empty) and negative [height] to zero. *)

val set_follow : t -> bool -> unit
(** Keep the newest rows in view as rows arrive. When not following, rows
    arriving or leaving above the screen move {!top}, so the rows on screen
    stay put. On edits a scrolled viewport tracks its first entry while
    visible, otherwise it keeps its position clamped to the remaining rows.
    Disabling follow when already stopped has no effect. *)

val top : t -> int

(** {2 Text} *)

val cell_text : ?plain:bool -> t -> int -> int -> string
(** [cell_text t entry col], formatted by the column's kind ([plain]: no
    thousands separators). A header shows its key in its level's column
    and aggregates in aggregated ones.
    @raise Invalid_argument for an unknown source row, group or column. *)
