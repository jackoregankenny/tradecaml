[← everything in tradecaml](../../README.md#libraries)

# `cal`: find out when a market opens and closes

Set trading hours in local time, then give any moment in UTC to find its trading session or
the next open or close. `Zone` converts between the two. Start with one of the calendars
below or supply your own week, holidays and short days. It works offline without system time
zone files or JavaScript date functions.

To use it, [install tradecaml](../../docs/building.md#install) and add `tradecaml.cal` to
`libraries` in your `dune` file.

In [this example](../../examples/cal_example.ml), the Friday after Thanksgiving ends
at 13:00 in New York. At 18:00 UTC the market is already closed.

```ocaml
open Cal
module F = Stdlib_upstream_compatible.Float_u

let () =
  let friday = Civil.days 2024 11 29 in
  let midnight = F.to_float (Civil.time_of_day friday) in
  let utc hour = F.of_float (midnight +. hour *. 3600.) in
  let s = Calendar.session_of Calendar.us_equities (utc 15.) in
  assert (s.#date = friday);
  assert (F.to_float s.#opens = F.to_float (utc 14.5));
  assert (F.to_float s.#closes = F.to_float (utc 18.));
  assert (not (Calendar.is_open Calendar.us_equities s.#closes))
```

| Name | What it does |
|---|---|
| [`Calendar`](calendar.mli) | Finds the trading session (one stretch of open hours) and the next opening or closing time |
| [`Civil`](civil.mli) | Converts Gregorian dates to day numbers, with 1 January 1970 as day zero |
| [`Zone`](zone.mli) | Converts between UTC and local time, including clock changes |

## Calendars you can start with

| Calendar | When it opens |
|---|---|
| `always_open` | All the time, with a new day at midnight UTC |
| `cme_globex` | Sunday to Thursday at 17:00 in Chicago until 16:00 the next day. Add holidays and changes for what you trade |
| `us_equities` | Weekdays from 09:30 to 16:00 in New York, with recurring holidays and early closes for 2020–2099 only |

For US shares, holidays include Good Friday and, from 2022, Juneteenth. Saturday holidays
move to Friday, except New Year’s Day, which leaves 31 December open. Sunday holidays move
to Monday. On 3 July, the Friday after Thanksgiving and 24 December, trading ends at
13:00 if the market opens that day.

**Add one-off closures yourself**, including storms and days of mourning such as
[9 January 2025](https://ir.theice.com/press/news-details/2024/The-New-York-Stock-Exchange-Will-Close-Markets-on-January-9-to-Honor-the-Passing-of-Former-President-Jimmy-Carter-on-National-Day-of-Mourning/default.aspx).
An exception replaces the whole trading date and leaves the original calendar alone.

```ocaml
let equities =
  Calendar.with_exceptions Calendar.us_equities [Civil.days 2025 1 9, Closed]
```

These examples leave out extra hours and pauses during trading.

## Set your own hours

Give `Calendar.create` a time zone and a week. Monday is 0. Count local seconds from
midnight at the start of the trading date. Use negative numbers for the previous evening.
Keep each end within 86,400 seconds either side of midnight. List the intervals in
order without overlaps. Here’s a week with a lunch break in Tokyo.

```ocaml
let week =
  List.init 5 (fun weekday ->
    Calendar.{ weekday; intervals = [32400, 41400; 45000, 55800] })

let tokyo = Calendar.create ~name:"Split day" ~zone:Zone.tokyo ~week ()
```

Each pair of times is one session. At 11:30 the morning is over. During lunch `session_of`
gives `NaN` for both times and `min_int` for the date. At 12:30 it gives the afternoon
session with the same date. `next_open` and `next_close` always look strictly ahead.
At the opening itself, use `session_of` to get that opening.

## When the clocks change

Times count seconds since 1970, ignoring leap seconds. Local time adds the number of
seconds east of Greenwich. For a label use `Zone.to_local (Calendar.zone cal) u`.
Supply your own table with `Zone.of_transitions` or a fixed difference with
`Zone.fixed ~name:"UTC+3" 10800`. Offsets must stay within 18 hours of UTC.

A repeated time means its first occurrence. For a skipped time, `Zone.of_local` moves it
forward by the length of the gap. For opening and closing times, `Zone.boundary` moves
everything in the gap to the instant the clocks change. This keeps times in order and
drops sessions entirely inside the gap. Each end uses its own offset, so a day can last
23 or 25 hours.

## Limits and tests

The rules come from tzdata `2026f-rearguard` and run through 2099. Outside the table
the nearest offset continues. Laws can change.

| Zone | First year |
|---|---|
| New York and Chicago | 1987 |
| London and Berlin | 1996 |
| Sydney | 2008 |
| Tokyo | 1952 |
| Hong Kong | 1980 |

The [tests](../../test/cal/test_calendar.ml) use NYSE Group's published
holiday and early close lists for
[2020–21](https://ir.theice.com/press/news-details/2019/NYSE-Group-Announces-2020-2021-and-2022-Holiday-and-Early-Closings-Calendar/default.aspx),
[2022–24](https://ir.theice.com/press/news-details/2021/NYSE-Group-Announces-2022-2023-and-2024-Holiday-and-Early-Closings-Calendar/default.aspx),
[2025](https://ir.theice.com/press/news-details/2024/NYSE-Group-Announces-2025-2026-and-2027-Holiday-and-Early-Closings-Calendar/default.aspx)
and [2026–28](https://ir.theice.com/press/news-details/2025/NYSE-Group-Announces-2026-2027-and-2028-Holiday-and-Early-Closings-Calendar/default.aspx).
Later years assume those rules continue. To remake the [time zone test data](../../test/cal/offsets.txt)
with Python’s `zoneinfo`, use the command in [the generator](../../test/cal/zoneinfo_fixture.py).

## Speed

Several cores can share calendars and zones. They remember the last place they looked.
Another search can change that hint, costing a fresh search but giving the same answer.
Long runs of closed dates take longer as it checks each day. With an empty week it
jumps straight between exceptions.

```sh
scripts/build.sh @test/cal/runtest @test/cal/js/js @examples/runtest
scripts/bench.sh cal_bench
```

On an Apple M4 Pro each row covers two million lookups going forward from 1 January 2020.
Times are nanoseconds per lookup. The last column counts new memory for small objects.

| Query | Step | ns/op | Minor words/op |
| --- | --- | ---: | ---: |
| New York offset | minute | 2.25 | 0.00000 |
| US equities open | second | 39.28 | 0.00000 |
| US equities session | minute | 37.18 | 0.00000 |
| Globex trade date | minute | 31.15 | 0.00000 |
| US equities next open | minute | 33.33 | 0.00000 |
| UTC next close | minute | 27.62 | 0.00000 |
