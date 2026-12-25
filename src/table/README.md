[← all libraries](../../README.md#libraries)

# `table` · `tradecaml.table`

The headless view state of a data table: what a browser table and a
terminal table both render from. It draws nothing. The core, `Datatable`,
is a schema of columns over a row source with filters, a quick search, a
stable multi-column sort, grouping with incremental aggregates and a totals
row, collapsible groups, and a viewport that can follow a log's tail. A
cell update re-places one row in O(log n) without allocating. Column
layout, selection, export and saved views are small modules over its
public API, held by the renderer.

```ocaml
open Table
let src = Source.of_columns ~nums:[| px; qty |] ~texts:[| sym |] ~length:n in
let t = Datatable.create
    Schema.[| column "sym" Text (Str 0);
              column "px" (Price { tick = 0.01 }) (Num 0);
              column "qty" (Number { decimals = 0 }) (Num 1) |] src in
Datatable.set_sort t [ (1, Desc) ];
Datatable.set_filter t ~col:0 (Some (Contains "a"));
Datatable.set_num t ~row:7 ~col:1 #101.25;           (* re-placed in O(log n) *)
let screen = Array.make 40 0 in
let shown = Datatable.window t ~top:(Datatable.top t) screen in
for i = 0 to shown - 1 do
  let e = screen.(i) in                              (* source row, or -1 - group *)
  ignore (Datatable.cell_text t e 1, Datatable.version_of t e)
done
```

## How it works

Two invariants, stated once at the top of [`datatable.ml`](datatable.ml):

1. **Visible rows.** One ordered sequence holds every placed source row and
   the header of every group with members. An entry is visible when it
   passes the filters (a header: its group has a passing row) and no group
   above it is collapsed. A filter or a collapse only re-marks entries; it
   never re-sorts.
2. **Incremental placement.** What a row contributed when it was placed
   (its leaf group, whether it passed, its aggregate values) is remembered,
   so it can be taken out without its old values, which the caller may
   already have overwritten. An update takes the row out, then places it
   again by binary search. Writing the value a cell already holds does
   nothing.

| Module | Does |
|---|---|
| `Source` | Rows by index, from columns the caller owns (`of_columns`) or from owned append-only storage (`log`). |
| `Schema` | The vocabulary: columns (a name, a kind, a field), predicates, sort directions, aggregates, pins; how each kind formats a number. |
| `Datatable` | The core: placement, rebuilds, the view (`view`/`set_view`), visible rows (`row`, `window`, `find`, `version_of`), groups, the viewport, cell text. |
| `Layout` | Column order, widths, pins and visibility, by schema index. |
| `Selection` | Ranges and the current row, held by entry so they survive a re-sort; header entries are dropped when the table regroups. |
| `Export` | TSV and CSV of any rows and columns, with a totals line. |
| `Saved` | The view and layout as tab-separated text, floats exact, version checked. |

Internal: `Entries` (blocks of 64 entries with a Fenwick tree over their
visible counts, so position ↔ entry is O(log n + 64)), `Order` (group keys,
then sort keys, then source index; a header sorts before its subtree),
`Groups` (the group tree in an open-addressing table), `Aggs` (below),
`Filter`, `Value` (comparison and hashing without polymorphic compare) and
`Exact` (float text that reads back bit for bit).

**Aggregates.** Sum, mean, weighted mean, count, min, max and last, per
group, kept as rows come and go. Sums are compensated (Neumaier), so adding
1e16, then 1, then removing 1e16 leaves 1. A min or max counts the rows
holding it: when the last of them leaves and nothing as extreme replaces
it, the group is *stale*, as it is after a removal leaves a non-finite sum or after
more removals than it has rows. A stale group is recomputed from its
cached values when next read, O(group), so the cost is amortised over that
many updates. A monotone column's max, or the newest row's last, never
goes stale.

**Export.** CSV quotes separators, line breaks and quotes. TSV replaces
tabs and line breaks with spaces. Both keep formula prefixes such as
`=`, `+`, `-` and `@`. When importing untrusted fields into a spreadsheet,
treat them as text.

**Repainting.** `version_of e` changes whenever what entry `e` shows
changes. A renderer remembers `(entry, version)` per screen slot and
repaints the slots that differ. Flashing a changed cell is the renderer's:
the same entry with a new version and different text. Versions are
compared with `<>` only, since they wrap after 2³¹ changes on JavaScript.

## OxCaml here

- `[@zero_alloc]`, checked in release builds: filter and search, the comparator, placing and re-placing a row (`appended` per row, `changed`, `set_num`, `set_text`), group lookup and creation, aggregate updates, `rows`, `row`, `window`, `find`, `version_of`.
- No `[@zero_alloc assume]` in this library. Growth (by half again) goes through [`Colstore.Grow`](../colstore/grow.mli), whose few functions are the only ones excluded from the check; amortised growth is the only allocation on those paths.
- `set_num` takes `float#`, so the call allocates nothing; the benchmark checks a caller with `[@zero_alloc]`.
- Not zero-alloc, by design: the view setters (they build state; a sort or grouping change sorts with `Array.stable_sort`), recomputing a stale group, text, export and saved views.
- js_of_ocaml: no Printf, no polymorphic compare, hash constants under 2³¹. [test/table/js](../../test/table/js) builds a program over every public module natively and with js_of_ocaml, requires the same output from both, and runs the bundle's guard on the JavaScript. Under JavaScript, grouping on a numeric column allocates (its hash uses `Int64`).

## Tested and measured

- **Property test** ([test/table/test_table.ml](../../test/table/test_table.ml)): 300 random streams of up to 300 steps, with blocks of 4, 5 or 64 entries so that small streams split blocks, grow the pool and walk deep Fenwick paths. Steps: appends, edits (through the table, or by writing the source and calling `changed`), filters of every kind, searches, multi-key sorts, one or two grouping levels, every aggregate, collapses and refreshes, in both orders. Values include ±1e16 and ±∞. After every step: the visible entries equal a naive reference (filter a list, stable-sort it, group it recursively); every visible group's aggregates and the totals equal an exact recomputation; `find` inverts `row`; `window` agrees with `row`; and the current viewport and selection agree through scrolling, following and saved-view restores; and every visible entry whose text changed has a new version.
- **More properties**: 20,000 random float bit patterns write and read back bit for bit; 300 random views and layouts survive `Saved.save` then `restore`.
- **Fixed tests**: saved views (search, exact floats, escaped tabs, unknown columns and lines skipped, unknown versions rejected); TSV and CSV with quoting and totals; selection export, the selection and current row through a re-sort, a filter and a regroup; following the tail; rows arriving and leaving above the screen; a caller-owned source growing; and one test for each of the review's findings: cancellation, a transient infinity, weights returning to zero, the max row rising and falling, the last row leaving, reads out of range, and unchanged writes.
- **Ten deliberate bugs** each make the tests fail: no min/max vacating, plain sums, no poisoning on infinity, no churn limit, no last vacating, collapse ignoring ancestors, a wrong newest-first tiebreak, a header not re-versioned when its aggregates change, `window` off by one, and a split dropping an entry.
- **Benchmark** ([bench/table_bench.ml](../../bench/table_bench.ml)): 100,000 rows (5,000 symbols, 5 books) on an M4 Pro, median of 5 runs, each op timed on a monotonic nanosecond clock.

  | | Time |
  |---|---|
  | Create (place every row) | 15 ms |
  | Filter `px > 500` (half pass) / quick search | 1.6 ms / 2.9 ms (best of 10) |
  | Sort by one numeric key / three mixed keys | 25 ms / 41 ms |
  | Group by book, then symbol (24,569 groups) | 81 ms |
  | Update the sort key of a random row, sort active | 0.64 µs mean, p50 0.50, p99 1.7 µs; 0 words |
  | Same, grouped two levels with sum and weighted mean | 1.35 µs mean, p99 3.3 µs |
  | A frame: 17 updates, then a 50-row × 5-column screen and the totals | 52 µs mean, p50 48, p99 94 µs |
  | `window` + `version_of`, 50 rows | 0.38 µs |

  A frame is 60 a second at 1,000 updates a second: 0.3% of a core. Its
  p99.9 (0.6 ms) is the amortised recompute of a large group, which with
  sums and a weighted mean comes once per as many updates as the group has
  rows.

## Not yet

Pushing filters, sorts and grouping to a server for tables too big to hold
(a windowed source). It was cut from this version because nothing ran
locally with it; it belongs in its own module. Also: auto-fit width and
conditional colour (renderer-side, from `cell_text` and the values); a
row-detail expander; removing rows or capping a log's length; freeing
emptied groups without a refresh; collapse state surviving `set_group` and
`refresh`; sorting groups by an aggregate.
