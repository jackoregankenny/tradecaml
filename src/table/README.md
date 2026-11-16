[← all libraries](../../README.md#libraries)

# `table` · `tradecaml.table`

The headless view state of a data table: what a browser table and a
terminal table both render from. It holds no drawing code. A schema of
columns over a row source, plus filters, quick search, multi-column stable
sort, grouping with incremental aggregates and a totals row, collapsible
groups, column order, widths, pins and visibility, selection, flash-on-change
times, a viewport that can follow a log's tail, TSV/CSV export and saved
views.

```ocaml
let src = Source.of_columns ~nums:[| px; qty |] ~texts:[| sym |] ~length:n in
let t = Datatable.create
    [| Datatable.column "sym" Text (Str 0);
       Datatable.column "px" (Price { tick = 0.01 }) (Num 0);
       Datatable.column "qty" (Number { decimals = 0 }) (Num 1) |] src in
Datatable.set_sort t [ (1, Desc) ];
Datatable.set_filter t ~col:0 (Some (Contains "a"));
Datatable.set_num t ~row:7 ~col:1 #101.25 ~now:#0.;  (* re-placed in O(log n) *)
for i = Datatable.top t to Datatable.top t + 40 do
  let e = Datatable.row t i in                       (* source row, or -1 - group *)
  ignore (Datatable.cell_text t e 1, Datatable.version t i)
done
```

| Piece | How it works |
|---|---|
| Sources | `Source.of_columns` reads `Column.t`s and string arrays the caller owns, by row index: no row objects. `Source.log` owns its storage and grows a row at a time (tape, fills, logs, news). `Source.windowed` keeps a bounded cache (row `r` in slot `r mod cache`) and asks for rows *i..j* through a callback; `Source.serve` answers from an in-memory source, for tests. |
| Order | Every row and group header is an entry in one sequence of blocks of 64, ordered by (group keys, sort keys, source index). A header sorts before everything sharing its key prefix, so a group's subtree is contiguous and starts with its header. A Fenwick tree over the blocks' visible counts maps a visible position to its entry and back in O(log n + 64). |
| Filters and search | Filtered-out and collapsed entries stay in the sequence, marked invisible. Changing a filter or the search is one pass re-marking rows and recomputing aggregates, never a sort. Predicates read the columns directly. |
| Updates | A changed or appended row is removed (its block is known) and re-inserted by binary search under the current order: O(log n · keys + 64). Rows are named by source index, so a row can be found even after the caller overwrote its values. |
| Groups | A tree under group 0 (the totals), found by (parent, key) in an open-addressing table. Each group keeps member and passing counts and, per aggregated column, the sum, non-nan count, weight and weighted sum, min and max. Each row caches what it contributed, so it can be taken back out after the caller has changed it. Min, max and last can't be undone by subtraction: when the extreme row leaves, the group is marked dirty and recomputed when read. |
| Versions | Every row and group has a version from one global clock, so a renderer that remembers `(row t i, version t i)` per slot repaints only slots that differ. `changed_at` and `change_dir` give each cell's last change time (the caller's clock) and direction for the flash. |
| Viewport | Following the tail keeps the bottom (oldest-first) or the top (newest-first) in view. When not following, rows added or removed above the screen move `top`, so what's on screen stays put. |
| Selection | The current row and row or cell ranges are held by entry, not position, so they stay on their rows through a re-sort. |
| Saved views | Lines of tab-separated text naming columns by name: order, widths, pins, visibility, filters (floats written exactly: short decimals when they read back, hex otherwise), sort, grouping and aggregates. Unknown columns and lines are skipped. |

A windowed source isn't held, so filters, search, sort and grouping can't
run locally: the table keeps them as state for the server to read, drops
the cache when they change, and shows rows in source order.

## OxCaml here

- `[@zero_alloc]`, checked in release builds: filter and search evaluation, the entry comparison, placing a row (`appended` per row, `changed`, `set_num`, `set_text`, `note_change`), group lookup and creation, aggregate updates, and the readers `rows`, `row`, `find` and `version`. Growth (row arrays, group arrays, blocks, the group table, flash columns) is in `[@zero_alloc assume]` slow paths through [`Grow`](../colstore/grow.mli).
- `set_num` takes `float#` value and time, so the call itself allocates nothing; the benchmark checks a caller with `[@zero_alloc]`.
- Not zero-alloc, by design: the view-state setters (they build new state; a sort or grouping change re-sorts with `Array.stable_sort`), recomputing a dirty min/max/last (O(group)), formatting (`cell_text`, `export`), `save` and `restore`.
- js_of_ocaml-safe: no Printf, no polymorphic compare (text compares and hashes are written out), hash constants under 2³¹. Numbers are formatted through [`Scale.Text`](../scale/text.mli).

## Tested and measured

- **Property test** ([test/table/test_table.ml](../../test/table/test_table.ml)): 300 random streams of up to 300 steps: appends, edits (through the table and by writing the source and calling `changed`), filters of every kind on every column, searches, multi-key sorts, one or two grouping levels, every aggregate, collapsing headers and full refreshes, in both newest-first and oldest-first order. After every step the visible entries must equal a naive reference (filter a list, stable-sort it, group it recursively), every aggregate of every visible group and the totals must match recomputation, and `find` must invert `row`. Breaking min/max invalidation, collapse of nested groups or the newest-first tiebreak each fails the tests. Fixed tests cover the saved-view round trip (including an exact float and tab-escaped text) and tolerance of unknown columns, TSV and CSV output with quoting and totals, selection export and selection surviving a re-sort, following the tail in both orders, flash times, and the windowed source's requests and cache.
- **Benchmark** ([bench/table_bench.ml](../../bench/table_bench.ml)): 100,000 rows (5,000 symbols, 5 books), on an M4 Pro, three runs.

  | | Time |
  |---|---|
  | Create (place every row) | 16–18 ms |
  | Filter `px > 500` (half pass), sorted or not | 1.6–1.9 ms |
  | Quick search `s12` over two text columns | 3.0–3.2 ms |
  | Sort by one numeric key / three mixed keys | 24–27 ms / 39–42 ms |
  | Group by book, then symbol (24,569 groups) | 78–80 ms |
  | Update the sort key of a random row, sort active | 0.5 µs mean (100-update batches p50 0.45, p99 1.0 µs), 0 words |
  | Same, grouped two levels with sum and weighted mean | 1.4 µs mean (p99 2.4 µs), 0 words |
  | Read a 50-row screen (`row` + `version`) | 4.8 µs |

  At 1,000 cell updates a second with a sort active that is 0.05% of a core (0.14% grouped).

## Not yet

Auto-fit width and conditional colour (renderer-side, from `cell_text` and
the values); a row-detail expander; capping a log's length; collapse state
surviving `set_group` and `refresh` (they rebuild the groups); sorting
groups by an aggregate; and pushing filters and sorts to a windowed source
in a structured form (it reads them through the accessors or `save`).
