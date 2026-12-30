#!/bin/sh
# Build the library-only bundle into dist/tradecaml.js.
# js_of_ocaml's release output is already minified (bun/esbuild only add
# bytes to it), so it ships as-is.
set -e
# Background priority + 2 jobs keeps the laptop cool (JOBS=N to override).
cd "$(dirname "$0")/.."
. scripts/env.sh
cool dune build --root . -j "${JOBS:-2}" --profile release src/js/tradecaml_js.bc.js
mkdir -p dist
cp -f _build/default/src/js/tradecaml_js.bc.js dist/tradecaml.js
chmod u+w dist/tradecaml.js
# Bundlers and CommonJS get the same object as the global.
printf '\nif(typeof module!=="undefined")module.exports=globalThis.tradecaml;\n' >> dist/tradecaml.js
f=dist/tradecaml.js
# Omit the filename and timestamp so the budget measures only bundle bytes.
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
gzip -9nc "$f" > "$tmp/bundle.gz"
size=$(wc -c < "$tmp/bundle.gz")
budget=$((75 * 1024))
printf '%s  raw %d  gzip %d' "$f" "$(wc -c < "$f")" "$size"
if command -v brotli >/dev/null; then
  brotli -c -q 11 "$f" > "$tmp/bundle.br"
  printf '  brotli %d' "$(wc -c < "$tmp/bundle.br")"
fi
printf '\n'
if [ "$size" -gt "$budget" ]; then
  echo "error: gzip bundle exceeds $budget bytes" >&2
  exit 1
fi

# Guard: polymorphic compare (Stdlib.max/min/compare, = on variants) links
# ~10 KB of int64/bigarray/marshal runtime, and Printf ~40 KB. Fail if either
# creeps back in.
pretty=$tmp/pretty.js
js_of_ocaml --pretty --opt 3 -o "$pretty" _build/default/src/js/tradecaml_js.bc-for-jsoo
bad=$(grep -o "function caml_\(compare_val\|format_float\|parse_format\|ml_output\)\b" "$pretty" | sort -u)
if [ -n "$bad" ]; then
  echo "error: heavyweight runtime linked into the bundle:" >&2
  echo "$bad" >&2
  exit 1
fi
echo "guard: no polymorphic compare, no Printf, no printing"
