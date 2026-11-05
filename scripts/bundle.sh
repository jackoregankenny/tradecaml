#!/bin/sh
# Build the library-only bundle into dist/tradecaml.js.
# js_of_ocaml's release output is already minified (bun/esbuild only add
# bytes to it), so it ships as-is.
set -e
# Background priority + 2 jobs keeps the laptop cool (JOBS=N to override).
cd "$(dirname "$0")/.."
eval "$(opam env --switch="$PWD/.oxcaml" --set-switch)"
taskpolicy -b dune build --root . -j "${JOBS:-2}" --profile release src/js/tradecaml_js.bc.js
mkdir -p dist
cp -f _build/default/src/js/tradecaml_js.bc.js dist/tradecaml.js
chmod u+w dist/tradecaml.js
# Bundlers and CommonJS get the same object as the global.
printf '\nif(typeof module!=="undefined")module.exports=globalThis.tradecaml;\n' >> dist/tradecaml.js
f=dist/tradecaml.js
printf '%s  raw %d  gzip %d  brotli %d\n' "$f" "$(wc -c <"$f")" \
  "$(gzip -9c "$f" | wc -c)" "$(brotli -c -q 11 "$f" | wc -c)"

# Guard: polymorphic compare (Stdlib.max/min/compare, = on variants) links
# ~10 KB of int64/bigarray/marshal runtime, and Printf ~40 KB. Fail if either
# creeps back in.
pretty=$(mktemp)
js_of_ocaml --pretty --opt 3 -o "$pretty" _build/default/src/js/tradecaml_js.bc-for-jsoo
bad=$(grep -o "function caml_\(compare_val\|format_float\|parse_format\)\b" "$pretty" | sort -u)
/bin/rm -f "$pretty"
if [ -n "$bad" ]; then
  echo "error: heavyweight runtime linked into the bundle:" >&2
  echo "$bad" >&2
  exit 1
fi
echo "guard: no polymorphic compare, no Printf"
