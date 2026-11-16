#!/bin/sh
# Fail if the heavyweight runtime scripts/bundle.sh guards against is linked.
bad=$(grep -o "function caml_\(compare_val\|format_float\|parse_format\)\b" "$1" | sort -u)
if [ -n "$bad" ]; then
  echo "error: heavyweight runtime linked into the table:" >&2
  echo "$bad" >&2
  exit 1
fi
