(** Headless view state for a data table: what a browser table and a
    terminal table both render from.

    A table is a schema (columns) over a {!Source.t}, plus view state:
    filters, a quick search, a multi-column stable sort, grouping with
    aggregates and a totals row, collapsed groups, column order, widths,
    pins and visibility, a selection, and a viewport that can follow the
    tail of a log. {!rows} and {!row} map visible positions to source rows
    and group headers; {!version} says which of them need repainting.

    {[
      let price = Column.create () in
      let sym = Array.make 3 "" in
      (* ... fill rows 0..2 ... *)
      let src = Source.of_columns ~nums:[| price |] ~texts:[| sym |] ~length:3 in
      let t = Datatable.create
          [| Datatable.column "Symbol" Text (Str 0);
             Datatable.column "Last" (Price { tick = 0.01 }) (Num 0) |] src in
      Datatable.set_sort t [ (1, Desc) ];
      Datatable.set_filter t ~col:0 (Some (Contains "a"));
      (* rows t visible; row t i is the source row at position i *)
      Datatable.set_num t ~row:2 ~col:1 #101.25 ~now:(Float_u.of_float (Unix.gettimeofday ()))
      (* row 2 moves to its new place: O(log n), no re-sort *)
    ]}

    {2 Cost}

    Rows are kept in one ordered sequence of blocks of 64 with a Fenwick
    tree over their visible counts. Filtered-out and collapsed rows stay in
    the sequence, marked invisible, so a filter or search change is one
    O(n) pass and never a sort. A sort or grouping change re-sorts
    (O(n log n)). Placing an appended or changed row is a removal and a
    binary search, O(log n · keys + 64), and {!row} is O(log n + 64).

    The per-row paths ({!appended} per row, {!changed}, {!set_num},
    {!set_text}, {!note_change}), filter evaluation, the comparisons and
    {!rows}, {!row}, {!find} and {!version} are [[@zero_alloc]] (checked in
    release builds), growth aside. Not zero-alloc: the view-state setters
    (they allocate the new state, and sort/group re-sort with
    [Array.stable_sort]), lazy min/max/last recomputation after the
    extreme row leaves a group (O(group)), formatting ({!cell_text},
    {!export}), {!save} and {!restore}.

    {2 Windowed sources}

    A {!Source.windowed} source isn't held, so filters, search, sort and
    grouping can't run here: the table keeps them as state (to save, and
    for the server to read through the accessors), drops the cache when
    they change, and shows source rows in source order. {!set_viewport}
    asks for the rows on screen. *)

type t

(** {2 Schema} *)

type field =
  | Num of int  (** a numeric field of the source *)
  | Str of int  (** a text field of the source *)

type kind =
  | Text
  | Number of { decimals : int }  (** thousands separators when displayed *)
  | Price of { tick : float }  (** decimals from the tick, rounded to it *)
  | Change of { decimals : int }  (** signed: [+1.25], [-0.50] *)
  | Bar of { decimals : int }  (** an inline magnitude bar; the renderer scales it *)
  | Spark  (** the renderer draws a sparkline; the field is its sort value *)
  | Custom of string  (** the renderer dispatches on the tag *)

type column = { name : string; kind : kind; field : field; width : int }

val column : ?width:int -> string -> kind -> field -> column
(** [width] in the renderer's units (default 10). [Text] needs a [Str]
    field; the numeric kinds need [Num]; [Custom] takes either. *)

type order =
  | Oldest_first  (** source order; following the tail keeps the bottom in view *)
  | Newest_first  (** reverse source order (logs, news); following keeps the top *)

val create : ?order:order -> column array -> Source.t -> t
(** Places the source's current rows.
    @raise Invalid_argument for a kind used with the wrong field, or a
    field the source doesn't have. *)

val schema : t -> column array
val source : t -> Source.t

(** {2 Source changes}

    Tell the table when the source changes, so it can place the rows. *)

val appended : t -> unit
(** Place the rows added since the last call (up to {!Source.length}). *)

val changed : t -> int -> unit
(** A source row's values changed: re-place it by the current filter, sort
    and grouping. Call it after changing one row and before changing the
    next, or the placement search can be misled by a row that has moved
    but not yet been re-placed (use {!refresh} for bulk changes). *)

val set_num : t -> row:int -> col:int -> float# -> now:float# -> unit
(** Write a numeric cell through the table: writes the source, records the
    change time and direction for flashing (if the value changed), and
    re-places the row if the column takes part in a filter, the sort, the
    grouping or an aggregate (otherwise only its version changes). The
    floats are unboxed ([Float_u.of_float v]) so the call allocates
    nothing. *)

val set_text : t -> row:int -> col:int -> string -> now:float# -> unit

val note_change : t -> row:int -> col:int -> dir:int -> now:float# -> unit
(** Record a flash for a cell the caller wrote itself ([dir] < 0 down,
    0 unchanged or text, > 0 up). Doesn't re-place the row: call
    {!changed}. *)

val refresh : t -> unit
(** Rebuild everything from the source (after bulk edits). O(n log n). *)

(** {2 Filters and search} *)

type pred =
  | Eq of float
  | Lt of float
  | Gt of float
  | Between of float * float  (** inclusive *)
  | One_of of float array
  | Is of string
  | Any_of of string array
  | Contains of string  (** case-insensitive (ASCII) *)

val set_filter : t -> col:int -> pred option -> unit
(** One filter per column; rows pass when every filter holds. [nan] fails
    every numeric test.
    @raise Invalid_argument for a text predicate on a number or the reverse. *)

val filter : t -> int -> pred option

val set_search : t -> string -> unit
(** A quick filter over every text column: each space-separated word must
    appear (case-insensitively) in one of them. [""] clears it. *)

val search : t -> string

(** {2 Sort and grouping} *)

type dir = Asc | Desc

val set_sort : t -> (int * dir) list -> unit
(** Columns by priority. Stable: ties keep source order (reversed for
    [Newest_first]). [nan] and missing values sort last either way; text
    compares by bytes. *)

val sort : t -> (int * dir) list

val set_group : t -> int list -> unit
(** Group by these columns, outermost first ([[]] for none). Groups are
    ordered by key, ascending unless the sort includes the column, which
    then gives the direction. A group's header comes before its rows. *)

val groups : t -> int list

type agg =
  | Sum
  | Mean
  | Wmean of int  (** weighted by another numeric column *)
  | Min
  | Max
  | Count
  | Last  (** the value in the most recently appended row *)

val set_agg : t -> col:int -> agg option -> unit
(** The aggregate shown for a column in group headers and the totals row,
    over the rows that pass the filters. Text columns take [Count] and
    [Last] only. [nan] values are skipped. *)

val agg : t -> int -> agg option

(** {2 The visible rows} *)

val rows : t -> int
(** Visible rows: group headers and the rows of expanded groups that pass
    the filters. *)

val row : t -> int -> int
(** [row t i], for [0 <= i < rows t]: the source row at visible position
    [i] ([>= 0]), or [-1 - g] for the header of group [g]. *)

val find : t -> int -> int
(** The visible position of an entry ({!row}'s result), or [-1]. *)

val version : t -> int -> int
(** The version of the entry at a visible position: it changes when the
    row's (or the group's) content changes. A renderer that remembers
    [(row t i, version t i)] per slot repaints only the slots that differ. *)

val layout_version : t -> int
(** Changes whenever entries are added, removed, moved or shown/hidden. *)

(** {2 Groups}

    Group [0] is the whole table: its aggregates are the totals row. *)

val group_level : t -> int -> int
(** 1 for the outermost level; 0 for the totals. *)

val group_parent : t -> int -> int
val group_count : t -> int -> int
(** Rows that pass the filters. *)

val group_key : t -> int -> string
(** The key, formatted by the level's column kind. *)

val group_key_num : t -> int -> float
(** The key of a numeric level ([nan] for text). *)

val agg_value : t -> group:int -> col:int -> float
(** The column's aggregate over the group; [nan] without one (or for
    [Last] of a text column: use {!cell_text}). *)

val set_collapsed : t -> int -> bool -> unit
val collapsed : t -> int -> bool
val collapse_all : t -> bool -> unit

(** {2 Flash on change} *)

val changed_at : t -> row:int -> col:int -> float
(** The [now] of the cell's last recorded change, [neg_infinity] if none. *)

val change_dir : t -> row:int -> col:int -> int
(** -1, 0 or 1. *)

(** {2 Columns}

    Columns are always named by schema index; display order is separate. *)

type pin = Unpinned | Left | Right

val display : t -> int array
(** The shown columns in display order: left-pinned, then unpinned, then
    right-pinned, each in column order. A fresh array. *)

val column_order : t -> int array
(** All columns, hidden ones included, in order (a fresh array). *)

val move_column : t -> col:int -> to_:int -> unit
(** Move a column to position [to_] of {!column_order}. *)

val set_width : t -> col:int -> int -> unit
val width : t -> int -> int
val set_pin : t -> col:int -> pin -> unit
val pin : t -> int -> pin
val set_hidden : t -> col:int -> bool -> unit
val hidden : t -> int -> bool

(** {2 Viewport} *)

val set_viewport : t -> top:int -> height:int -> unit
(** The rows on screen. Turns following off. A windowed source is asked
    for the rows shown (and a screen either side). *)

val set_follow : t -> bool -> unit
(** Follow the tail: the newest rows stay in view as rows arrive (bottom
    for [Oldest_first], top for [Newest_first]). When not following, rows
    added or removed above the viewport move [top] so the rows on screen
    stay put. *)

val follow : t -> bool
val top : t -> int
val height : t -> int

(** {2 Selection}

    Selections are held by entry and column, not by position, so they stay
    on the same rows when the table re-sorts. *)

val set_current : t -> int -> unit
(** The current row, by visible position ([-1] for none). *)

val current : t -> int
(** Its visible position, or -1 if none or hidden. *)

val select_rows : t -> int -> int -> unit
(** Add the visible rows [a..b] (either order) to the selection. *)

val select_cells : t -> row_a:int -> col_a:int -> row_b:int -> col_b:int -> unit
(** Add the cells between two (visible position, display column) corners. *)

val clear_selection : t -> unit

val selected : t -> row:int -> col:int -> bool
(** By visible position and display column. *)

(** {2 Text and export} *)

val cell_text : ?plain:bool -> t -> int -> int -> string
(** [cell_text t entry col]: a cell as text, formatted through
    {!Scale.Text}. For a group header, the key in the level's column and
    the aggregate in aggregated columns. [plain] drops thousands
    separators. *)

type format = Tsv | Csv

val export : ?selection:bool -> t -> format -> string
(** A header line of column names, then the visible rows (or, with
    [selection], the selected rows and the columns any selected cell is
    in), in display order, numbers [plain]. Group headers export like
    rows; a ["Total"] line ends the export when there are aggregates. CSV
    quotes fields with commas, quotes or line breaks; TSV turns tabs and
    line breaks into spaces. *)

(** {2 Saved views} *)

val save : t -> string
(** Column order, widths, pins and visibility; filters; sort; grouping and
    aggregates, as lines of tab-separated text naming columns by
    {!column.name}. *)

val restore : t -> string -> unit
(** Apply a saved view. Unknown columns and lines are skipped; columns
    the view doesn't mention keep their settings and go after the named
    ones. *)
