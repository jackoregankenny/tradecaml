#!/bin/sh
# Check the FIX session against QuickFIX/Go, over localhost.
#   scripts/check-quickfix.sh
# Needs Go, and downloads QuickFIX the first time, so it isn't in @runtest.
set -eu
cd "$(dirname "$0")/.."
. scripts/env.sh
target=test/fix/quickfix/check.exe
scripts/build.sh "$target"
tmp=$(mktemp -d "${TMPDIR:-/tmp}/quickfix.XXXXXXXX")
children=
cleanup() {
  for child in $children; do
    kill "$child" 2>/dev/null || :
    wait "$child" 2>/dev/null || :
  done
  rm -rf "$tmp"
}
trap cleanup EXIT
trap 'exit 130' INT TERM HUP
(
  cd test/fix/quickfix
  cool go build -p 2 -mod=readonly -o "$tmp/peer" .
  go list -m -f '{{.Dir}}' github.com/quickfixgo/quickfix > "$tmp/module"
)
spec=$(cat "$tmp/module")/spec
result=0
# QuickFIX aligns each session start with the next whole second.
# Run the three independent versions together.
versions="FIX.4.2 FIX.4.4 FIXT.1.1"
for role in initiator acceptor; do
  cases="traffic cut restore gap"
  if [ "$role" = initiator ]; then
    cases="$cases reset idle bad-id low peer-bad-id peer-low"
  fi
  for scenario in $cases; do
    for version in $versions; do
      dir="$tmp/$version-$role-$scenario"
      mkdir "$dir"
      "_build/default/$target" "$tmp/peer" "$spec" "$dir" "$version" "$role" "$scenario" 2>"$dir/log" &
      children="$children $!"
    done
    for version in $versions; do
      set -- $children
      if wait "$1"; then
        echo "ok   $version $role $scenario"
      else
        echo "FAIL $version $role $scenario"
        tail -n 25 "$tmp/$version-$role-$scenario/log" >&2
        result=1
      fi
      shift
      children="$*"
    done
  done
done
exit "$result"
