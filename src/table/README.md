[← everything in tradecaml](../../README.md#libraries)

# `table`: sort, filter and group a changing table

Give it rows and columns. It tells you what to draw and which rows changed, even while
prices move and the table is sorted. Draw it yourself or use the
[browser table](../web/README.md#a-live-table).

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.table` to
`libraries` in your `dune` file.

Here `sym` is an array of stock codes. `px` and `qty` are [number columns](../colstore/column.mli)
for prices and amounts. Each holds `n` rows. Sort by price,
keep codes containing “a”, change the price in source row 7 and read up to 40 visible rows.
[Try a smaller working example](../../examples/table_example.ml).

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

| Name | What it does |
|---|---|
| [`Source`](source.mli) | Reads your own columns with `of_columns` or keeps a growing list of rows with `log` |
| [`Schema`](schema.mli) | Describes each column, its field, format, filters, sort order and totals |
| [`Datatable`](datatable.mli) | Sorts, searches and groups rows, follows new rows and tells you which cells to draw |
| [`Layout`](layout.mli) | Keeps column order, widths, hidden columns and columns pinned in place |
| [`Selection`](selection.mli) | Keeps the current row and selected ranges through a sort. Regrouping drops selected headings |
| [`Export`](export.mli) | Writes any rows and columns, with totals, as comma- or tab-separated text |
| [`Saved`](saved.mli) | Saves and restores the view and layout as versioned tab-separated text, keeping numbers exact |

## Update one row

Always use the original row number, even after sorting. Change a cell through the table
or edit your own columns and call `changed`. The table remembers the row’s old group,
filter result and share of the totals. It can remove that row and find its new place
without sorting again. Writing the same value does nothing.

A filter or a closed group hides entries in place. A heading shows only if a row in its
group passes. Closing a group hides everything below it, even inside another group.
Changing the sort or grouping sorts the table again. Use `view` and `set_view` to read
and restore the settings.

## Draw just what changed

Use `row` for one visible position, `find` for the reverse and `window` for a screenful.
Keep the entry and its `version_of` at each screen position. Redraw if either changes.
To flash a cell, look for the same entry with a new version and different text.
**Compare versions only with `<>`.** In JavaScript the count can pass its largest number and
turn negative, so a newer version can be the smaller one.

## Totals and export

Groups keep a sum, average, weighted average, count, minimum, maximum and last value.
The sum keeps small amounts even next to big ones. Add 1e16, add 1 and take away 1e16
and you still have 1.

Reading a total can mean going back over that group. This happens if the last row holding
an extreme or the last value leaves without a replacement, a removal leaves an infinite
or invalid sum, or there have been more removals than rows. A steadily rising maximum
or a new last row doesn’t need that extra work.

CSV quotes separators, line breaks and quotes. TSV replaces tabs and line breaks with
spaces. **Import untrusted fields into spreadsheets as text.** Both formats keep `=`,
`+`, `-` and `@` at the start, which a spreadsheet may read as a formula.

## Limits

The rows must fit in memory. There’s no server sorting, filtering or grouping. You can’t
remove rows, cap a log, expand a row for details or sort groups by a total. Empty groups
keep their space until `refresh`. Both `refresh` and `set_group` forget which groups were
closed. Your drawing code handles automatic widths and colours based on values.

The release compiler checks that searching, filtering, placing and finding rows, updating
totals and reading versions need no new memory apart from [growth](../colstore/grow.mli).
Changing views, recalculating groups, making text, exporting and saving can need more.
In JavaScript, grouping by a number also needs memory.

## The parts inside the table

[How rows stay in order](datatable.ml).

| Name | What it does |
|---|---|
| [`Entries`](entries.mli) | Counts visible entries in blocks of 64 to find a screen position quickly |
| [`Order`](order.mli) | Compares groups, then sort columns, then source rows, with headings first |
| [`Groups`](groups.mli) | Finds groups and their parents |
| [`Aggs`](aggs.mli) | Keeps each group’s totals as rows change |
| [`Filter`](filter.mli) | Checks whether a row passes |
| [`Value`](value.mli) | Compares cell values and makes keys for looking them up |
| [`Exact`](exact.mli) | Writes numbers so they read back bit for bit |

## Tests and speed

[The tests](../../test/table/test_table.ml) try 300 runs of up to 300 changes with
blocks of 4, 5 or 64 entries. After every change they compare the rows and group headings
with a list filtered, sorted and grouped from scratch. They check totals, scrolling,
selection, following new rows, saved views, versions and every way to find a row.

They try two levels of groups, both sort directions, all filters and totals, values of
±1e16 and infinities. They read back 20,000 random floating-point values and 300 saved
views and layouts. When restoring a view, unknown columns and lines are skipped, but an unknown format
version is rejected. Fixed cases check that behaviour, exports, changes above the screen
and past mistakes. All ten mistakes put in on purpose failed the tests.
[JavaScript checks](../../test/table/js) require the same output as the native program.

Run `scripts/bench.sh table_bench`. The [test](../../bench/table_bench.ml) used 100,000
rows, 5,000 stock codes and five books on an M4 Pro. These are the middle of five runs
unless marked otherwise. Half the calls finished by p50 and 99% by p99.

| | Time |
|---|---|
| Create (place every row) | 15 ms |
| Filter `px > 500` (half pass) / quick search | 1.6 ms / 2.9 ms (best of 10) |
| Sort by one numeric key / three mixed keys | 25 ms / 41 ms |
| Group by book, then symbol (24,569 groups) | 81 ms |
| Update the sort key of a random row, sort active | 0.64 µs mean, p50 0.50, p99 1.7 µs, 0 words |
| Same, grouped two levels with sum and weighted mean | 1.35 µs mean, p99 3.3 µs |
| A frame: 17 updates, then a 50-row × 5-column screen and the totals | 52 µs mean, p50 48, p99 94 µs |
| `window` + `version_of`, 50 rows | 0.38 µs |

At 60 frames and 1,000 changes a second this took 0.3% of one core. 99.9% of frames
finished within 0.6 ms. The slower frames include recalculating a large group. With a
sum and weighted average this happens about once per group’s worth of updates.
