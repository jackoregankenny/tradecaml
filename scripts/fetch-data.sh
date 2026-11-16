#!/bin/sh
# Real market data for tests and benchmarks, into data/ (gitignored).
#
#   scripts/fetch-data.sh              # list datasets and what's cached
#   scripts/fetch-data.sh itch-head    # fetch one (idempotent)
#
# Nothing in the libraries depends on these: tests that need one skip when
# it's missing, so ordinary runs stay offline. Each dataset downloads once.
set -e
cd "$(dirname "$0")/.."
DATA=${TRADECAML_DATA:-data}

ITCH_DAY=12302019.NASDAQ_ITCH50.gz      # Nasdaq TotalView-ITCH 5.0, 30 Dec 2019
ITCH_URL="https://emi.nasdaq.com/ITCH/Nasdaq%20ITCH/$ITCH_DAY"
ITCH_BYTES=3524013057                   # as listed by Nasdaq

# The start of the day, uncompressed and cut at a message boundary: the
# system event, the stock directory and the first trading messages. Streamed,
# so only ~1/3 of its size is downloaded. Messages are a 2-byte big-endian
# length, then the message.
itch_head() {
  out="$DATA/itch/12302019.head.itch"
  [ -f "$out" ] && { echo "cached: $out"; return; }
  mkdir -p "$DATA/itch"
  echo "fetching the first 64 MB of $ITCH_DAY ..."
  curl -sfL "$ITCH_URL" | gunzip 2>/dev/null | head -c 67108864 > "$out.part" || true
  python3 - "$out.part" <<'EOF'
import sys
p = sys.argv[1]
b = open(p, "rb").read()
i = 0
while i + 2 <= len(b) and i + 2 + int.from_bytes(b[i:i+2], "big") <= len(b):
    i += 2 + int.from_bytes(b[i:i+2], "big")
open(p, "wb").write(b[:i])
EOF
  [ -s "$out.part" ] || { rm -f "$out.part"; echo "error: nothing downloaded" >&2; exit 1; }
  mv "$out.part" "$out"
  echo "wrote $out ($(wc -c < "$out" | tr -d ' ') bytes)"
}

# The whole day, compressed (3.5 GB): for full-day decoder and replay runs.
itch_day() {
  out="$DATA/itch/$ITCH_DAY"
  [ -f "$out" ] && [ "$(wc -c < "$out" | tr -d ' ')" = "$ITCH_BYTES" ] && { echo "cached: $out"; return; }
  mkdir -p "$DATA/itch"
  echo "fetching $ITCH_DAY (3.5 GB, resumable) ..."
  curl -fL -C - -o "$out" "$ITCH_URL"
  [ "$(wc -c < "$out" | tr -d ' ')" = "$ITCH_BYTES" ] || { echo "error: size mismatch" >&2; exit 1; }
  gzip -t "$out"
  echo "wrote $out"
}

list() {
  printf '%-10s %-8s %s\n' itch-head "$([ -f "$DATA/itch/12302019.head.itch" ] && echo cached || echo -)" \
    "Nasdaq ITCH 5.0, first 64 MB of 30 Dec 2019"
  printf '%-10s %-8s %s\n' itch-day "$([ -f "$DATA/itch/$ITCH_DAY" ] && echo cached || echo -)" \
    "Nasdaq ITCH 5.0, all of 30 Dec 2019 (3.5 GB)"
}

[ $# -eq 0 ] && { list; exit 0; }
for d in "$@"; do
  case $d in
    itch-head) itch_head ;;
    itch-day) itch_day ;;
    *) echo "unknown dataset: $d" >&2; list >&2; exit 2 ;;
  esac
done
