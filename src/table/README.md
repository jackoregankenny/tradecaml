[← all libraries](../../README.md#libraries)

# `table` · `tradecaml.table`

The headless view state of a data table: what a browser table and a
terminal table both render from. It draws nothing. A schema of columns over
a row source, plus filters, quick search, a stable multi-column sort,
grouping with incremental aggregates and a totals row, collapsible groups,
a column layout, a selection, flash-on-change times, a viewport that can
follow a log's tail, TSV/CSV export and saved views.

```ocaml
open Table
let src = Source.of_columns ~nums:[| px; qty |] ~texts:[| sym |] ~length:n in
let t = Datatable.create
    Schema.[| column "sym" Text (Str 0);
              column "px" (Price { tick = 0.01 }) (Num 0);
              column "qty" (Number { decimals = 0 }) (Num 1) |] src in
Datatable.set_sort t [ (1, Desc) ];
Datatable.set_filter t ~col:0 (Some (Contains "a"));
Datatable.set_num t ~row:7 ~col:1 #101.25 ~now:#0.;  (* re-placed in O(log n) *)
for i = Datatable.top t to Datatable.top t + 40 do
  let e = Datatable.row t i in                       (* source row, or -1 - group *)
  ignore (Datatable.cell_text t e 1, Datatable.version t i)
done
```

## How it works

Two invariants, stated once at the top of [`datatable.ml`](datatable.ml):

1. **Visible rows.** One ordered sequence holds every placed source row and
   the header of every group with members. An entry is visible when it
   passes the filters (a header: its group has a passing row) and no group
   above it is collapsed. `rows` is the visible count; `row i` is the
   visible entry at `i`. A filter or a collapse only re-marks entries; it
   never re-sorts.
2. **Incremental placement.** What a row contributed when it was placed
   (its leaf group, whether it passed, its aggregate values) is remembered,
   so it can be taken out without its old values, which the caller may
   already have overwritten. An update takes the row out, then places it
   again by binary search.

The public modules are `Source`, `Schema`, `Layout` and `Datatable`. The
others are internal, each with its own `.mli`:

| Module | Does |
|---|---|
| `Source` | Rows by index from columns the caller owns (`of_columns`), owned append-only storage (`log`), or a bounded cache that asks for rows *i..j* through a callback (`windowed`; `serve` answers from memory, for tests). |
| `Schema` | The vocabulary: columns (a name, a kind, a field), predicates, sort directions, aggregates, pins; how each kind formats a number. |
| `Layout` | Column order, widths, pins and visibility. Columns are always named by schema index. |
| `Datatable` | Composes the rest: placement, rebuilds, the viewport, selection, text, export, saved views. |
| `Entries` | The ordered entries with visibility: blocks of 64 with a Fenwick tree over their visible counts, so position ↔ entry is O(log n + 64). Each entry remembers its block, so it can be removed without a comparison. |
| `Order` | The comparator: group keys outermost first, then sort keys, then source index. A header sorts before its key prefix, so a group's subtree is one contiguous run. |
| `Groups` | The group tree, found by (parent, key) in an open-addressing table; member and passing counts, collapse, versions. |
| `Aggs` | Sum, count, weight and weighted sum, min, max and last per (group, column), kept incrementally. A leaving extreme marks the group dirty, and min/max/last are recomputed when next read. |
| `Filter` | Per-column predicates and the quick search, evaluated against the source without allocating. |
| `Value` | Comparison, equality and hashing of raw values: no polymorphic compare, and gaps (`nan`, `""`) sort last either way. |
| `Flash`, `Selection`, `Export`, `Saved`, `Exact` | Change times and directions; ranges held by entry so they survive a re-sort; TSV/CSV quoting; the saved-view text format; float text that reads back exactly. |

A windowed source isn't held, so filters, search, sort and grouping can't
run locally. The table keeps them as state for the server to read, drops
the cache when they change, and shows rows in source order.

## OxCaml here

- `[@zero_alloc]`, checked in release builds: filter and search evaluation, the comparator, placing and re-placing a row (`appended` per row, `changed`, `set_num`, `set_text`), group lookup and creation, aggregate updates, and `rows`, `row`, `find`, `version`.
- Seven `[@zero_alloc assume] [@inline never]` sites, each a growth slow path that grows by half again or doubles, so it is rare: row arrays (`Datatable.grow_rows`), entry ids and the block pool (`Entries.grow_ids`, `grow_blocks`), groups and their hash table (`Groups.grow`, `rehash`), aggregate storage (`Aggs.grow`), and owned text columns (`Source.grow_texts`). Each grows only the arrays that are short.
- `set_num` takes `float#` for the value and the time, so the call allocates nothing; the benchmark checks a caller with `[@zero_alloc]`.
- Not zero-alloc, by design: the view setters (they build new state; a sort or grouping change sorts with `Array.stable_sort`), recomputing a dirty min/max/last (O(group)), and text, export and saved views.
- Safe for js_of_ocaml: no Printf, no polymorphic compare (a JS build passes `scripts/bundle.sh`'s guard), hash constants under 2³¹. Numbers are formatted through [`Scale.Text`](../scale/text.mli).

## Tested and measured

- **Property test** ([test/table/test_table.ml](../../test/table/test_table.ml)): 300 random streams of up to 300 steps each. Steps include appends, edits (through the table, and by writing the source and calling `changed`), filters of every kind, searches, multi-key sorts, one or two grouping levels, every aggregate, collapses and refreshes, in both orders. After every step, the visible entries must equal a naive reference (filter a list, stable-sort it, group it recursively), every visible group's aggregates and the totals must match recomputation, and `find` must invert `row`. Three deliberate bugs each make the tests fail: no min/max invalidation, collapse ignoring ancestor groups, and a wrong newest-first tiebreak. The test also caught a real regression during the refactor: new groups starting with stale aggregates.
- **Fixed tests**: the saved-view round trip, including an exact float and escaped tabs, and tolerance of unknown columns and bad lines; TSV and CSV with quoting and totals; selection export, the selection and the current row surviving a re-sort; following the tail in both orders; flash; the windowed source's requests, cache and readable query; a caller-owned source growing.
- **Benchmark** ([bench/table_bench.ml](../../bench/table_bench.ml)): 100,000 rows (5,000 symbols, 5 books) on an M4 Pro, median of 8 runs.

  | | Time |
  |---|---|
  | Create (place every row) | 13.5 ms |
  | Filter `px > 500` (half pass), sorted or not | 1.8 ms |
  | Quick search over two text columns | 3.2 ms |
  | Sort by one numeric key / three mixed keys | 27 ms / 44 ms |
  | Group by book, then symbol (24,569 groups) | 82 ms |
  | Update the sort key of a random row, sort active | 0.6 µs mean (100-update batches p50 0.5, p99 1.2–1.4 µs), 0 words |
  | Same, grouped two levels with sum and weighted mean | 1.4 µs |
  | Read a 50-row screen (`row` + `version`) | 5.2 µs |

  At 1,000 cell updates a second with a sort active that is 0.06% of a core.

## Not yet

Auto-fit width and conditional colour (renderer-side, from `cell_text` and
the values); a row-detail expander; capping a log's length; collapse state
surviving `set_group` and `refresh`; sorting groups by an aggregate;
pushing structured filters and sorts to a windowed source. Cut in the
tightening pass, to add back deliberately if needed: `note_change`,
`layout_version`, `collapse_all`, `group_count`, `group_key_num`, the
`schema`, `source`, `agg`, `height` and `follow` getters, `cell_text
?plain`, and `Bar`'s `decimals`.
