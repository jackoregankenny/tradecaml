"""Regenerate with python3 test/cal/zoneinfo_fixture.py > test/cal/offsets.txt.

Read the same system tzdata directory for the version and the TZif files.
For these zones there is at most one transition per UTC day. Bisect each
day with a changed offset to its first changed second.
"""
from datetime import datetime, timezone
from pathlib import Path
from zoneinfo import TZPATH, ZoneInfo

ROOT = next(Path(p) for p in TZPATH if (Path(p) / "tzdata.zi").exists())
ZONES = {
    "UTC": 1970,
    "America/New_York": 1987,
    "America/Chicago": 1987,
    "Europe/London": 1996,
    "Europe/Berlin": 1996,
    "Asia/Tokyo": 1952,
    "Asia/Hong_Kong": 1980,
    "Australia/Sydney": 2008,
}


def january(year):
    return int(datetime(year, 1, 1, tzinfo=timezone.utc).timestamp())


def transitions(zone, start):
    def offset(t):
        return int(datetime.fromtimestamp(t, zone).utcoffset().total_seconds())

    prev = offset(start)
    yield str(prev)
    for end in range(start + 86400, january(2100) + 1, 86400):
        if offset(end) != prev:
            lo, hi = end - 86400, end
            while hi - lo > 1:
                mid = (lo + hi) // 2
                if offset(mid) == prev:
                    lo = mid
                else:
                    hi = mid
            prev = offset(hi)
            yield f"{hi}:{prev}"


print((ROOT / "tzdata.zi").read_text().splitlines()[0])
for name, year in ZONES.items():
    with (ROOT / name).open("rb") as f:
        print(name, year, *transitions(ZoneInfo.from_file(f), january(year)))
