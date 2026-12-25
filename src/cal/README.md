# cal

Link `tradecaml.cal` for Gregorian dates, UTC offsets and trading sessions.
The caller supplies the schedule. The library needs no system time-zone
files, network connection or JavaScript date APIs.

From [cal_example.ml](../../examples/cal_example.ml), the Friday after
Thanksgiving closes at 13:00 New York time.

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

## Trading hours

A trade date is a [Civil](civil.mli) day number (0 is 1970-01-01).
Give [Calendar.create](calendar.mli) a zone and a week of opening intervals.
Weekdays start at 0 for Monday. Each endpoint counts local seconds from
midnight starting the trade date. A negative value falls on the previous
evening. For example, a split day in Tokyo could use the following week.

```ocaml
let week =
  List.init 5 (fun weekday ->
    Calendar.{ weekday; intervals = [32400, 41400; 45000, 55800] })

let tokyo = Calendar.create ~name:"Split day" ~zone:Zone.tokyo ~week ()
```

Each interval is a session. At 11:30 the morning session is over. During
lunch, `session_of` returns an unboxed record with NaN endpoints and
`date = min_int`. At 12:30 it returns the afternoon session with the same
trade date as the morning. Both `next_open` and `next_close` look strictly
ahead. At an opening instant, use `session_of` for that opening.

An exception replaces the whole trade date. For example, supply an
additional closure without changing the shared calendar.

```ocaml
let equities =
  Calendar.with_exceptions Calendar.us_equities [Civil.days 2025 1 9, Closed]
```

The weekly template and sorted exceptions stay separate. Queries check a
cached position in the exceptions, binary search on a miss and walk the
following days in order. Even an overnight session ends by the midnight
after its trade date. With offsets bounded by 18 hours, the previous UTC
day is therefore early enough to start the search. An empty weekly template
jumps between exceptions. Long runs of closures take linear time.

## Shipped examples and limits

- `always_open` splits time at every UTC midnight.
- `cme_globex` opens at 17:00 Chicago on Sunday through Thursday and closes
  at 16:00 the following day. Supply product holidays and other changes.
- `us_equities` uses 09:30–16:00 New York and generates recurring NYSE
  holidays for 2020–2099. It includes Good Friday and, from 2022,
  Juneteenth. Saturday holidays move to Friday except New Year's Day,
  which leaves December 31 open. Sunday holidays move to Monday.
  July 3, the Friday after Thanksgiving and December 24 close at 13:00
  when trading days. Outside this range only the weekly hours apply.

The [tests](../../test/cal/test_calendar.ml) use NYSE Group's published
holiday and early close lists for
[2020–21](https://ir.theice.com/press/news-details/2019/NYSE-Group-Announces-2020-2021-and-2022-Holiday-and-Early-Closings-Calendar/default.aspx),
[2022–24](https://ir.theice.com/press/news-details/2021/NYSE-Group-Announces-2022-2023-and-2024-Holiday-and-Early-Closings-Calendar/default.aspx),
[2025](https://ir.theice.com/press/news-details/2024/NYSE-Group-Announces-2025-2026-and-2027-Holiday-and-Early-Closings-Calendar/default.aspx)
and [2026–28](https://ir.theice.com/press/news-details/2025/NYSE-Group-Announces-2026-2027-and-2028-Holiday-and-Early-Closings-Calendar/default.aspx).
Later years project those rules. Supply special closures for storms, days
of mourning such as [January 9, 2025](https://ir.theice.com/press/news-details/2024/The-New-York-Stock-Exchange-Will-Close-Markets-on-January-9-to-Honor-the-Passing-of-Former-President-Jimmy-Carter-on-National-Day-of-Mourning/default.aspx)
and other one-offs. These examples omit extended hours and intraday halts.

## Time zones

[Zone](zone.mli) expands rules into sorted transitions once. Use
`Zone.of_transitions` for an exported table or `Zone.fixed ~name:"UTC+3" 10800`
for a constant offset. UTC and local timestamps use Unix seconds without
leap seconds. Local timestamps are UTC plus the offset east of Greenwich.
Use `Zone.to_local (Calendar.zone cal) u` for a wall-clock label.

In a repeated hour, local times resolve to the earlier occurrence.
`Zone.of_local` shifts a skipped time forward by the gap. Session endpoints
use `Zone.boundary`, which instead maps the whole gap to the transition.
This preserves the order of endpoints and drops intervals entirely inside
the gap. Resolving each endpoint separately allows 23- and 25-hour days.

The shipped tables reflect tzdata `2026f-rearguard` through 2099, starting
in 1987 for New York and Chicago, 1996 for London and Berlin, 2008 for
Sydney, 1952 for Tokyo and 1980 for Hong Kong. Before and after the tables,
the nearest offset continues. Future legislation can change those rules.
Regenerate the [fixture](../../test/cal/offsets.txt) with Python's
`zoneinfo` using the command in [the generator](../../test/cal/zoneinfo_fixture.py).

Domains can share both calendars and zones. Each search reads an atomic
index once and checks it against immutable tables. A concurrent query can
evict the hint and cause another binary search. No correctness property
depends on which query last set the index.

## Checks

```sh
scripts/build.sh @test/cal/runtest @test/cal/js/js @examples/runtest
scripts/bench.sh cal_bench
```

On an Apple M4 Pro, `scripts/bench.sh cal_bench` measured the following
over two million forward queries per row, starting January 1, 2020.

| Query | Step | ns/op | Minor words/op |
| --- | --- | ---: | ---: |
| New York offset | minute | 2.25 | 0.00000 |
| US equities open | second | 39.28 | 0.00000 |
| US equities session | minute | 37.18 | 0.00000 |
| Globex trade date | minute | 31.15 | 0.00000 |
| US equities next open | minute | 33.33 | 0.00000 |
| UTC next close | minute | 27.62 | 0.00000 |
